list(
  method = "explanatory_irt",
  title = "Explanatory item response model for ordered answers",
  definition = "Partial credit model: the log odds of category k against k - 1 are ability plus a step k that all items share, plus the effects of person and item characteristics. Ability is normal around 0. Positive effects make higher answers more likely, as in lme4 and eirm. Items get no random effect unless asked for.",
  cases = list(
    list(
      name = "One person and one item characteristic, three categories",
      given = c(
        d = "one row for each answer: person, item, group (0 or 1, belongs to the person), wording (0 or 1, belongs to the item) and score (0, 1 or 2)"
      ),
      asks = c(
        wording = "effect of wording, positive if it makes higher answers more likely",
        group = "effect of group, positive if it makes higher answers more likely",
        step1 = "step from 0 to 1: the log odds of 1 against 0 when ability, group and wording are 0",
        step2 = "step from 1 to 2, in the same way",
        sd_of_ability = "standard deviation of ability"
      ),
      only_if = "the package estimates the full partial credit model, and not the approximation by pairs of categories",
      data = quote({
        # Each person and item in a row of its own. True effects: group 0.5, wording 0.7.
        set.seed(401)
        d <- expand.grid(person = 1:400, item = 1:8)
        d$group <- rbinom(400, 1, 0.5)[d$person]
        d$wording <- rep(0:1, 4)[d$item]
        eta <- rnorm(400)[d$person] + 0.5 * d$group + 0.7 * d$wording
        p <- cbind(1, exp(eta + 0.6), exp(2 * eta + 0.1))
        p <- p / rowSums(p)
        u <- runif(nrow(d))
        d$score <- (u > p[, 1]) + (u > p[, 1] + p[, 2])
      }),
      truth = list(wording = 0.7059, group = 0.6028, step1 = 0.6086, step2 = -0.5389, sd_of_ability = 0.9704),
      within = 0.02,
      working = "No calculation by hand: a maximum likelihood search written for this and TAM agree to 0.0002. The effects are within 0.11 of the true values, as expected with 400 people.",
      right = list(
        "own maximum likelihood" = function(d) {
          d <- d$d; node <- seq(-5, 5, length.out = 61); w <- dnorm(node) / sum(dnorm(node))
          f <- function(q) {
            fixed <- q[1] * d$wording + q[2] * d$group; ability <- exp(q[5]) * node
            ll <- sapply(ability, function(t) {
              one <- fixed + t + q[3]; two <- one + fixed + t + q[4]
              rowsum(cbind(0, one, two)[cbind(seq_along(one), d$score + 1)] - log(1 + exp(one) + exp(two)), d$person)
            })
            -sum(log(exp(ll) %*% w))
          }
          q <- optim(rep(0, 5), f, method = "BFGS")$par; c(q[1:4], exp(q[5]))
        },
        "TAM::tam.mml with a design for the steps" = function(d) {
          d <- d$d[order(d$d$item, d$d$person), ]
          x <- matrix(d$score, 400); A <- array(0, c(8, 3, 3)); A[, , 1] <- outer(rep(0:1, 4), 0:2)
          A[, 2:3, 2] <- 1; A[, 3, 3] <- 1
          m <- TAM::tam.mml(x, Y = d$group[1:400], A = A, verbose = FALSE)
          c(m$xsi$xsi[1], m$beta[2, 1], m$xsi$xsi[2:3], sqrt(m$variance[1]))
        }
      ),
      wrong = list(
        "pairs of categories, without calling it an approximation" = function(d) {
          d <- d$d
          long <- rbind(transform(d[d$score <= 1, ], step = "1", up = score), transform(d[d$score >= 1, ], step = "2", up = score - 1))
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), long, binomial, nAGQ = 15)
          c(lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        },
        "every item has steps of its own as well" = function(d) {
          d <- d$d; d$item <- factor(d$item)
          long <- rbind(transform(d[d$score <= 1, ], step = "1", up = score), transform(d[d$score >= 1, ], step = "2", up = score - 1))
          m <- lme4::glmer(up ~ 0 + item + group + step + (1 | person), long, binomial, nAGQ = 0)
          c(0, lme4::fixef(m)["group"], lme4::fixef(m)[c("item1", "step2")], 1)
        },
        "cumulative instead of neighbouring categories" = function(d) {
          d <- d$d
          long <- rbind(transform(d, step = "1", up = score >= 1), transform(d, step = "2", up = score >= 2))
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), long, binomial, nAGQ = 0)
          c(lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        },
        "ignores that answers of a person belong together" = function(d) {
          d <- d$d
          long <- rbind(transform(d[d$score <= 1, ], step = "1", up = score), transform(d[d$score >= 1, ], step = "2", up = score - 1))
          c(coef(glm(up ~ 0 + wording + group + step, binomial, long)), 0)
        },
        "effects on difficulty instead of easiness" = function(d) {
          d <- d$d
          long <- rbind(transform(d[d$score <= 1, ], step = "1", up = score), transform(d[d$score >= 1, ], step = "2", up = score - 1))
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), long, binomial, nAGQ = 15)
          c(-lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        }
      )
    ),
    list(
      name = "The same data, with the approximation by pairs of categories",
      given = c(
        d = "one row for each answer: person, item, group (0 or 1, belongs to the person), wording (0 or 1, belongs to the item) and score (0, 1 or 2)"
      ),
      asks = c(
        wording = "effect of wording, positive if it makes higher answers more likely",
        group = "effect of group, positive if it makes higher answers more likely",
        step1 = "step from 0 to 1: the log odds of 1 against 0 when ability, group and wording are 0",
        step2 = "step from 1 to 2, in the same way",
        sd_of_ability = "standard deviation of ability"
      ),
      only_if = "the plan says that the package uses the approximation by pairs of neighbouring categories",
      data = quote({
        set.seed(401)
        d <- expand.grid(person = 1:400, item = 1:8)
        d$group <- rbinom(400, 1, 0.5)[d$person]
        d$wording <- rep(0:1, 4)[d$item]
        eta <- rnorm(400)[d$person] + 0.5 * d$group + 0.7 * d$wording
        p <- cbind(1, exp(eta + 0.6), exp(2 * eta + 0.1))
        p <- p / rowSums(p)
        u <- runif(nrow(d))
        d$score <- (u > p[, 1]) + (u > p[, 1] + p[, 2])
      }),
      also = quote({
        # A score of 0 is a no at step 1, 1 is a yes at step 1 and a no at step 2, 2 is a yes at step 2.
        long <- rbind(transform(d[d$score <= 1, ], step = "1", up = score), transform(d[d$score >= 1, ], step = "2", up = score - 1))
      }),
      truth = list(wording = 0.6577, group = 0.5764, step1 = 0.5185, step2 = -0.4646, sd_of_ability = 0.8156),
      within = 0.025,
      working = "No calculation by hand: a maximum likelihood search written for this and lme4 agree to 0.0001. The faster calculation that lme4 uses by default (Laplace) differs by up to 0.021. All effects are smaller than in the first case, which has the full model.",
      right = list(
        "own maximum likelihood" = function(d) {
          l <- d$long; node <- seq(-5, 5, length.out = 61); w <- dnorm(node) / sum(dnorm(node)); two <- l$step == "2"
          f <- function(q) {
            fixed <- q[1] * l$wording + q[2] * l$group + ifelse(two, q[4], q[3])
            ll <- sapply(exp(q[5]) * node, function(t) rowsum(l$up * (fixed + t) - log1p(exp(fixed + t)), l$person))
            -sum(log(exp(ll) %*% w))
          }
          q <- optim(rep(0, 5), f, method = "BFGS")$par; c(q[1:4], exp(q[5]))
        },
        "lme4::glmer" = function(d) {
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), d$long, binomial, nAGQ = 15)
          c(lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        },
        "lme4::glmer with its default (Laplace)" = function(d) {
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), d$long, binomial)
          c(lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        }
      ),
      wrong = list(
        "effects on difficulty instead of easiness" = function(d) {
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), d$long, binomial, nAGQ = 15)
          c(-lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        },
        "steps compared with all lower categories" = function(d) {
          long <- rbind(transform(d$d, step = "1", up = score >= 1), transform(d$d, step = "2", up = score >= 2))
          m <- lme4::glmer(up ~ 0 + wording + group + step + (1 | person), long, binomial, nAGQ = 0)
          c(lme4::fixef(m), sqrt(lme4::VarCorr(m)$person[1]))
        }
      )
    )
  ),
  warnings = c(
    "Pairs of neighbouring categories in a logistic mixed model are an approximation. A package that uses them has to say so in its documentation and with its results.",
    "If every item has steps of its own, an item characteristic explains nothing that is left. The model must do without them, or treat items as random.",
    "State the direction: here a positive effect means easier, or more agreement.",
    "Say which categories are compared: neighbouring ones (partial credit) or all lower against all higher ones (graded).",
    "Items never fit their characteristics perfectly. Without a random effect for items, the standard errors of item effects are too small."
  ),
  decisions = c(
    "Pairs of neighbouring categories in a logistic mixed model give smaller effects than the full model. Do they count as right, as wrong, or as an approximation?" =
      "As an approximation that has to be named. The second case has its numbers.",
    "Should items get a random effect by default?" =
      "No.",
    "Should a positive effect mean an easier item?" =
      "Yes, if the model is estimated as in eirm or lme4."
  ),
  sources = c("Masters (1982), Psychometrika.", "De Boeck and Wilson (2004), Explanatory Item Response Models.")
)
