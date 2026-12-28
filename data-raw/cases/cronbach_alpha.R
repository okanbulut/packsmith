list(
  method = "cronbach_alpha",
  title = "Coefficient alpha",
  definition = "k / (k - 1) * (1 - sum of the item variances / variance of the total score), for k items.",
  cases = list(
    list(
      name = "Five people, three items, by hand",
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5), i2 = c(2, 1, 4, 3, 5), i3 = c(1, 3, 2, 5, 4))
      }),
      truth = c(alpha = 57 / 68),
      within = 0.001,
      working = "Each item has variance 2.5, together 7.5. The total scores are 4, 6, 9, 12 and 14 with variance 17. 3/2 * (1 - 7.5/17) = 0.8382.",
      right = list(
        "own formula" = function(d) 3 / 2 * (1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x))),
        "psych::alpha" = function(d) psych::alpha(d$x)$total$raw_alpha,
        "ltm::cronbach.alpha" = function(d) ltm::cronbach.alpha(d$x)$alpha
      ),
      wrong = list(
        "without the factor k / (k - 1)" = function(d) 1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x)),
        "variance of the mean score" = function(d) 3 / 2 * (1 - sum(apply(d$x, 2, var)) / var(rowMeans(d$x)))
      )
    ),
    list(
      name = "Items with unequal variances, exact covariances",
      data = quote({
        # Every item correlates 0.5 with every other, and the standard deviations differ.
        set.seed(1)
        s <- c(1, 1, 2, 3)
        covariance <- (0.5 + 0.5 * diag(4)) * outer(s, s)
        z <- scale(matrix(rnorm(200 * 4), 200), scale = FALSE)
        x <- z %*% solve(chol(cov(z))) %*% chol(covariance)
        colnames(x) <- paste0("i", 1:4)
      }),
      truth = c(alpha = 4 / 3 * (1 - 15 / 32)),
      within = 0.001,
      working = "The variances add up to 1 + 1 + 4 + 9 = 15. The variance of the total is 15 + 2 * 0.5 * (1 + 2 + 3 + 2 + 3 + 6) = 32. 4/3 * (1 - 15/32) = 0.7083. Standardized alpha would be 4 * 0.5 / (1 + 3 * 0.5) = 0.8.",
      right = list(
        "own formula" = function(d) 4 / 3 * (1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x))),
        "psych::alpha" = function(d) psych::alpha(d$x)$total$raw_alpha,
        "ltm::cronbach.alpha" = function(d) ltm::cronbach.alpha(d$x)$alpha
      ),
      wrong = list(
        "standardized alpha" = function(d) { r <- mean(cor(d$x)[lower.tri(diag(4))]); 4 * r / (1 + 3 * r) }
      )
    ),
    list(
      name = "An item keyed the other way",
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5), i2 = c(2, 1, 4, 3, 5), i3 = c(5, 3, 4, 1, 2))
      }),
      truth = c(alpha = -0.375),
      within = 0.001,
      working = "i3 is the third item of the first case, reversed. The total scores are 8, 6, 11, 8 and 12 with variance 6. 3/2 * (1 - 7.5/6) = -0.375. A negative alpha is a result, not an error.",
      right = list(
        "own formula" = function(d) 3 / 2 * (1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x))),
        "psych::alpha" = function(d) psych::alpha(d$x, warnings = FALSE)$total$raw_alpha,
        "ltm::cronbach.alpha" = function(d) ltm::cronbach.alpha(d$x)$alpha
      ),
      wrong = list(
        "reverses the item without saying so" = function(d) psych::alpha(d$x, check.keys = TRUE, warnings = FALSE)$total$raw_alpha,
        "sets negative values to 0" = function(d) max(0, 3 / 2 * (1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x))))
      )
    ),
    list(
      name = "Missing answers: only people who answered everything",
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5, 5, NA), i2 = c(2, 1, 4, 3, 5, NA, 1), i3 = c(1, 3, 2, 5, 4, 1, 4))
      }),
      truth = c(alpha = 57 / 68),
      within = 0.001,
      working = "The first five people are those of the first case, so alpha is the same.",
      right = list(
        "own formula" = function(d) { x <- na.omit(d$x); 3 / 2 * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) },
        "psych::alpha, complete cases" = function(d) psych::alpha(na.omit(d$x))$total$raw_alpha
      ),
      wrong = list(
        "counts a missing answer as 0" = function(d) { x <- d$x; x[is.na(x)] <- 0; 3 / 2 * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) },
        "pairwise, without saying so" = function(d) psych::alpha(d$x)$total$raw_alpha
      )
    )
  ),
  warnings = c(
    "Alpha equals the reliability only if all items measure one trait equally well. Otherwise it is usually too low, and with correlated errors it can be too high.",
    "Raw and standardized alpha differ when items have different variances. Say which one is returned.",
    "A negative alpha usually means that an item was not reversed. Report it, and never reverse items silently."
  ),
  questions = c(
    "Should people with a missing answer be left out by default? The draft says yes. psych::alpha() uses all pairs instead."
  ),
  sources = "Cronbach (1951), Psychometrika."
)
