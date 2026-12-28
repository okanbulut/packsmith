list(
  method = "rasch_model",
  title = "Rasch model",
  definition = "The log odds of a right answer are ability minus difficulty. Difficulties are compared after setting their mean to 0. Estimation is marginal (ability is normal) unless asked otherwise.",
  cases = list(
    list(
      name = "Three items that fit the model perfectly",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong"
      ),
      asks = c(
        difficulty = "difficulty of each item, after subtracting their mean"
      ),
      data = quote({
        # Among people with one right answer, the counts are 4 to 2 to 1. The same holds for two.
        patterns <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0), c(0, 0, 1),
                          c(1, 1, 0), c(1, 0, 1), c(0, 1, 1), c(1, 1, 1))
        x <- patterns[rep(1:8, c(120, 80, 40, 20, 80, 40, 20, 120)), ]
        colnames(x) <- paste0("i", 1:3)
      }),
      truth = list(difficulty = c(-log(2), 0, log(2))),
      within = 0.01,
      working = "Among people with one right answer, the chance that it is item i is exp(-b_i) divided by the sum over the items. Counts of 80, 40 and 20 therefore mean steps of log(2) = 0.6931. The groups with 0 and 3 and with 1 and 2 right answers are equally large, so a normal distribution of ability fits perfectly too.",
      right = list(
        "eRm::RM (conditional)" = function(d) { b <- -eRm::RM(d$x)$betapar; b - mean(b) },
        "mirt (marginal)" = function(d) { b <- -mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "Rasch", verbose = FALSE, TOL = 1e-7), simplify = TRUE)$items[, "d"]; b - mean(b) },
        "TAM::tam.mml (marginal)" = function(d) { b <- TAM::tam.mml(d$x, verbose = FALSE, control = list(conv = 1e-6))$xsi$xsi; b - mean(b) }
      ),
      wrong = list(
        "joint estimation without correction" = function(d) { b <- TAM::tam.jml(d$x, bias = FALSE, verbose = FALSE)$xsi; b - mean(b) },
        "easiness instead of difficulty" = function(d) eRm::RM(d$x)$betapar,
        "log odds of the proportion right" = function(d) { b <- -qlogis(colMeans(d$x)); b - mean(b) }
      )
    ),
    list(
      name = "A thousand people, ten items",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong"
      ),
      asks = c(
        difficulty = "difficulty of each item, after subtracting their mean"
      ),
      data = quote({
        set.seed(10)
        difficulty <- c(-1.5, -1.2, -0.8, -0.4, -0.1, 0.1, 0.4, 0.8, 1.2, 1.5)
        theta <- rnorm(1000, 0.3, 1.1)
        x <- sapply(difficulty, function(b) (runif(1000) < plogis(theta - b)) * 1)
        colnames(x) <- paste0("i", 1:10)
      }),
      truth = list(difficulty = c(-1.325, -1.173, -0.904, -0.314, -0.071, 0.110, 0.420, 0.692, 1.163, 1.402)),
      within = 0.03,
      working = "No calculation by hand: the marginal estimates of mirt and TAM agree to 0.0001. Conditional estimates (eRm) differ by at most 0.005, so they pass too. All are within 0.18 of the true difficulties, as expected with a thousand people.",
      right = list(
        "eRm::RM (conditional)" = function(d) { b <- -eRm::RM(d$x)$betapar; b - mean(b) },
        "mirt (marginal)" = function(d) { b <- -mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "Rasch", verbose = FALSE), simplify = TRUE)$items[, "d"]; b - mean(b) },
        "TAM::tam.mml (marginal)" = function(d) { b <- TAM::tam.mml(d$x, verbose = FALSE)$xsi$xsi; b - mean(b) }
      ),
      wrong = list(
        "joint estimation without correction" = function(d) { b <- TAM::tam.jml(d$x, bias = FALSE, verbose = FALSE)$xsi; b - mean(b) },
        "divided by 1.7" = function(d) { b <- -eRm::RM(d$x)$betapar; (b - mean(b)) / 1.7 }
      )
    )
  ),
  warnings = c(
    "Programs fix the scale in different ways: the mean difficulty, the first item or the mean ability is 0. Compare only after setting the mean difficulty to 0.",
    "Some programs return easiness, which is difficulty with the sign changed.",
    "Joint maximum likelihood without a correction spreads the difficulties too far, by about k / (k - 1) for k items.",
    "People with no or all answers right have no finite maximum likelihood estimate of ability."
  ),
  decisions = c(
    "Should conditional or marginal estimation be the default?" =
      "Marginal."
  ),
  sources = c("Rasch (1960), Probabilistic Models for Some Intelligence and Attainment Tests.", "Andersen (1970), Journal of the Royal Statistical Society B, on conditional estimation.")
)
