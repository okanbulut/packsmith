list(
  method = "cronbach_alpha",
  title = "Coefficient alpha",
  definition = "k / (k - 1) * (1 - sum of the item variances / variance of the total score), for k items. The variance of the total is the sum of all variances and covariances. With missing answers, each of them uses everyone who gave the answers it needs.",
  cases = list(
    list(
      name = "Five people, three items, by hand",
      given = c(
        x = "answers, with people in rows and items in columns"
      ),
      asks = c(
        alpha = "raw coefficient alpha, not standardized"
      ),
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5), i2 = c(2, 1, 4, 3, 5), i3 = c(1, 3, 2, 5, 4))
      }),
      truth = list(alpha = 57 / 68),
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
      given = c(
        x = "scores, with people in rows and items in columns"
      ),
      asks = c(
        alpha = "raw coefficient alpha, not standardized"
      ),
      data = quote({
        # Every item correlates 0.5 with every other, and the standard deviations differ.
        set.seed(1)
        s <- c(1, 1, 2, 3)
        covariance <- (0.5 + 0.5 * diag(4)) * outer(s, s)
        z <- scale(matrix(rnorm(200 * 4), 200), scale = FALSE)
        x <- z %*% solve(chol(cov(z))) %*% chol(covariance)
        colnames(x) <- paste0("i", 1:4)
      }),
      truth = list(alpha = 4 / 3 * (1 - 15 / 32)),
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
      given = c(
        x = "answers, with people in rows and items in columns"
      ),
      asks = c(
        alpha = "raw coefficient alpha of the items as they are, without reversing any"
      ),
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5), i2 = c(2, 1, 4, 3, 5), i3 = c(5, 3, 4, 1, 2))
      }),
      truth = list(alpha = -0.375),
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
      name = "Missing answers: everyone counts",
      given = c(
        x = "answers, with people in rows and items in columns, with missing ones"
      ),
      asks = c(
        alpha = "raw coefficient alpha, not standardized"
      ),
      data = quote({
        x <- cbind(i1 = c(1, 2, 3, 4, 5, 5, NA), i2 = c(2, 1, 4, 3, 5, NA, 1), i3 = c(1, 3, 2, 5, 4, 1, 4))
      }),
      truth = list(alpha = 0.6756),
      within = 0.001,
      working = "Each variance uses everyone who answered the item, and each covariance everyone who answered both items. The variances are 8/3, 8/3 and 52/21, together 7.8095. The covariances are 2 (five people), 14/15 (six) and 4/15 (six), together 3.2. The variance of the total is 7.8095 + 2 * 3.2 = 14.2095. 3/2 * (1 - 7.8095/14.2095) = 0.6756.",
      right = list(
        "own formula, pair by pair" = function(d) {
          x <- d$x; v <- c <- 0
          for (i in 1:3) for (j in 1:3) {
            both <- !is.na(x[, i]) & !is.na(x[, j]); p <- x[both, i]; q <- x[both, j]
            s <- sum((p - mean(p)) * (q - mean(q))) / (sum(both) - 1); if (i == j) v <- v + s; c <- c + s
          }
          3 / 2 * (1 - v / c)
        },
        "psych::alpha" = function(d) psych::alpha(d$x, warnings = FALSE)$total$raw_alpha
      ),
      wrong = list(
        "leaves out people with a missing answer" = function(d) { x <- na.omit(d$x); 3 / 2 * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) },
        "leaves them out of the total only (ltm)" = function(d) ltm::cronbach.alpha(d$x, na.rm = TRUE)$alpha,
        "counts a missing answer as 0" = function(d) { x <- d$x; x[is.na(x)] <- 0; 3 / 2 * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) }
      )
    )
  ),
  warnings = c(
    "Alpha equals the reliability only if all items measure one trait equally well. Otherwise it is usually too low, and with correlated errors it can be too high.",
    "Packages disagree about missing answers: psych uses all pairs of answers, ltm takes the variance of the total score only from people without a missing answer. Say how many people had one, and what was done.",
    "Raw and standardized alpha differ when items have different variances. Say which one is returned.",
    "A negative alpha usually means that an item was not reversed. Report it, and never reverse items silently."
  ),
  decisions = c(
    "Should people with a missing answer be left out by default?" =
      "No. The cases use all answers that exist, pair by pair, as psych::alpha() does."
  ),
  sources = "Cronbach (1951), Psychometrika."
)
