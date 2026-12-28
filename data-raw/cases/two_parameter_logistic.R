list(
  method = "two_parameter_logistic",
  title = "Two-parameter logistic model",
  definition = "The probability of a right answer is 1 / (1 + exp(-a * (theta - b))), with discrimination a and difficulty b, and without the constant 1.7. Ability has mean 0 and standard deviation 1.",
  cases = list(
    list(
      name = "One item: probability and information",
      given = c(
        a = "discrimination of one item",
        b = "its difficulty",
        theta = "three abilities"
      ),
      asks = c(
        probability = "probability of a right answer at each ability",
        information = "information of the item at each ability"
      ),
      data = quote({
        a <- 1.5
        b <- 0.5
        theta <- c(-1, 0.5, 2)
      }),
      truth = list(probability = c(0.0953, 0.5, 0.9047), information = c(0.1941, 0.5625, 0.1941)),
      within = 0.001,
      working = "1 / (1 + exp(1.5 * 1.5)) = 0.0953. The information is a^2 * p * (1 - p), so 2.25 * 0.25 = 0.5625 at theta = b.",
      right = list(
        "own formulas" = function(d) { p <- plogis(d$a * (d$theta - d$b)); c(p, d$a^2 * p * (1 - p)) },
        "mirt" = function(d) {
          sv <- mirt::mirt(data.frame(x = c(0, 1, 0, 1), y = c(0, 1, 1, 0)), 1, "2PL", pars = "values")
          sv$value[sv$name == "a1"] <- d$a; sv$value[sv$name == "d"] <- -d$a * d$b; sv$est <- FALSE
          m <- mirt::mirt(data.frame(x = c(0, 1, 0, 1), y = c(0, 1, 1, 0)), 1, "2PL", pars = sv, verbose = FALSE)
          i <- mirt::extract.item(m, 1); c(mirt::probtrace(i, d$theta)[, 2], mirt::iteminfo(i, d$theta))
        }
      ),
      wrong = list(
        "with the constant 1.7" = function(d) { p <- plogis(1.7 * d$a * (d$theta - d$b)); c(p, (1.7 * d$a)^2 * p * (1 - p)) },
        "a * theta - b" = function(d) { p <- plogis(d$a * d$theta - d$b); c(p, d$a^2 * p * (1 - p)) },
        "information without squaring a" = function(d) { p <- plogis(d$a * (d$theta - d$b)); c(p, d$a * p * (1 - p)) }
      )
    ),
    list(
      name = "Ability of three people from known items (EAP)",
      given = c(
        a = "discrimination of each item",
        b = "difficulty of each item",
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong"
      ),
      asks = c(
        eap = "ability of each person by EAP, with a standard normal prior",
        sd = "standard deviation of the posterior distribution of each person"
      ),
      only_if = "the package can score people with known item parameters",
      data = quote({
        a <- c(1, 1.5, 0.8, 2)
        b <- c(-1, 0, 0.5, 1)
        x <- rbind(c(1, 1, 0, 0), c(1, 1, 1, 1), c(0, 0, 0, 0))
        colnames(x) <- paste0("i", 1:4)
      }),
      truth = list(eap = c(0.1545, 1.3549, -1.0727), sd = c(0.6577, 0.6830, 0.7560)),
      within = 0.005,
      working = "The items have a = 1, 1.5, 0.8, 2 and b = -1, 0, 0.5, 1. EAP is the mean, and SD the standard deviation, of the ability given the answers, with a standard normal prior. The integrals were calculated numerically with integrate(). catR agrees.",
      right = list(
        "own integration" = function(d) {
          one <- function(x) {
            f <- function(t, k) sapply(t, function(u) { p <- plogis(d$a * (u - d$b)); u^k * prod(ifelse(x == 1, p, 1 - p)) * dnorm(u) })
            m <- sapply(0:2, function(k) integrate(f, -10, 10, k = k, rel.tol = 1e-10)$value); c(m[2] / m[1], sqrt(m[3] / m[1] - (m[2] / m[1])^2))
          }
          t(apply(d$x, 1, one))
        },
        "catR::eapEst" = function(d) {
          bank <- cbind(d$a, d$b, 0, 1)
          t(apply(d$x, 1, function(x) {
            e <- catR::eapEst(bank, x, lower = -6, upper = 6, nqp = 121)
            c(e, catR::eapSem(e, bank, x, lower = -6, upper = 6, nqp = 121))
          }))
        }
      ),
      wrong = list(
        "maximum likelihood" = function(d) {
          t(apply(d$x, 1, function(x) c(optimize(function(u) sum(dbinom(x, 1, plogis(d$a * (u - d$b)), log = TRUE)), c(-4, 4), maximum = TRUE)$maximum, 1)))
        },
        "most likely value (MAP) called EAP" = function(d) {
          t(apply(d$x, 1, function(x) {
            o <- optim(0, function(u) -sum(dbinom(x, 1, plogis(d$a * (u - d$b)), log = TRUE)) - dnorm(u, log = TRUE), method = "BFGS", hessian = TRUE); c(o$par, 1 / sqrt(o$hessian))
          }))
        }
      )
    ),
    list(
      name = "Two thousand people, eight items",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong"
      ),
      asks = c(
        a = "discrimination of each item",
        b = "difficulty of each item, not the intercept"
      ),
      data = quote({
        set.seed(11)
        a <- c(0.7, 0.9, 1.1, 1.3, 1.5, 1.7, 1.0, 1.4)
        b <- c(-1.5, 1, -0.5, 0.5, 0, -1, 1.5, 0.8)
        theta <- rnorm(2000)
        x <- sapply(1:8, function(j) (runif(2000) < plogis(a[j] * (theta - b[j]))) * 1)
        colnames(x) <- paste0("i", 1:8)
      }),
      truth = list(
        a = c(0.686, 0.992, 1.046, 1.185, 1.396, 1.758, 0.943, 1.414),
        b = c(-1.470, 0.869, -0.371, 0.485, 0.024, -0.959, 1.576, 0.812)
      ),
      within = 0.05,
      working = "No calculation by hand: mirt and ltm differ by at most 0.001. All are within 0.14 of the true values, as expected with two thousand people.",
      right = list(
        "mirt" = function(d) mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "2PL", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b")],
        "ltm::ltm" = function(d) coef(ltm::ltm(d$x ~ z1, control = list(GHk = 41)))[, 2:1]
      ),
      wrong = list(
        "discrimination for the constant 1.7" = function(d) { k <- coef(ltm::ltm(d$x ~ z1))[, 2:1]; k[, 1] <- k[, 1] / 1.7; k },
        "intercept instead of difficulty" = function(d) mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "2PL", verbose = FALSE), simplify = TRUE)$items[, c("a1", "d")],
        "Rasch model instead" = function(d) { k <- coef(ltm::rasch(d$x)); cbind(k[, 2], k[, 1]) }
      )
    )
  ),
  warnings = c(
    "Say whether the constant 1.7 is used. It changes a, not b.",
    "Many programs estimate the intercept d = -a * b. Convert it before calling it difficulty.",
    "With all or no answers right, maximum likelihood gives no finite ability. EAP does, but pulls it towards 0.",
    "The sign of a can turn around for the whole test. Check that most items have a positive a."
  ),
  decisions = c(
    "Should the constant 1.7 be left out by default?" =
      "Yes."
  ),
  sources = "Birnbaum (1968), in Statistical Theories of Mental Test Scores, by Lord and Novick."
)
