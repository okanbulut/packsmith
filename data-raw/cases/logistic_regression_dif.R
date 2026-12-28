list(
  method = "logistic_regression_dif",
  title = "Logistic regression DIF",
  definition = "Three logistic models of the answer to one item: total score; score and group; score, group and their product. Twice the difference of the log-likelihoods tests uniform DIF (model 2 against 1), non-uniform DIF (3 against 2) or both (3 against 1, 2 degrees of freedom). The effect size is the difference in Nagelkerke's R squared, for both kinds together. By the limits of Jodoin and Gierl it is negligible (A) below 0.035 or if the test is not significant, moderate (B) below 0.07, and large (C) from there.",
  cases = list(
    list(
      name = "Uniform DIF in item 1, non-uniform in item 2, none in item 3",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong",
        group = "the group of each person: reference or focal"
      ),
      asks = c(
        uniform = "likelihood ratio chi-squared for uniform DIF in items i1, i2 and i3: adding the group to the total score",
        nonuniform = "likelihood ratio chi-squared for non-uniform DIF in these items: adding the product of total score and group to both",
        r2_change = "change in Nagelkerke's R squared for these items, for both kinds of DIF together",
        size = "size of DIF for these items by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C)"
      ),
      data = quote({
        set.seed(6)
        n <- 600
        group <- rep(c("reference", "focal"), each = n)
        focal <- group == "focal"
        theta <- rnorm(2 * n)
        difficulty <- c(0, 0, 0, seq(-1.2, 1.2, length.out = 9))
        x <- sapply(1:12, function(j) {
          slope <- if (j == 2) ifelse(focal, 0.5, 1.8) else 1.2
          (runif(2 * n) < plogis(slope * (theta - difficulty[j] - 0.9 * (j == 1) * focal))) * 1
        })
        colnames(x) <- paste0("i", 1:12)
      }),
      truth = list(
        uniform = c(76.4705, 0.2164, 0.6842), nonuniform = c(0.0237, 28.8844, 1.5395),
        r2_change = c(0.0612, 0.0243, 0.0018), size = c(2, 1, 1)
      ),
      within = c(uniform = 0.02, nonuniform = 0.02, r2_change = 0.001, size = 0.5),
      working = "No calculation by hand: R itself, a maximum likelihood search written for this and difR agree to four digits. Large values are expected for the uniform test of i1 and the non-uniform test of i2 only.",
      right = list(
        "stats::glm" = function(d) {
          s <- rowSums(d$x); r2 <- function(m) (1 - exp((m$deviance - m$null.deviance) / 1200)) / (1 - exp(-m$null.deviance / 1200))
          out <- sapply(1:3, function(j) {
            m1 <- glm(d$x[, j] ~ s, binomial); m2 <- update(m1, . ~ . + d$focal); m3 <- glm(d$x[, j] ~ s * d$focal, binomial)
            change <- r2(m3) - r2(m1); significant <- pchisq(m1$deviance - m3$deviance, 2, lower.tail = FALSE) < 0.05
            c(m1$deviance - m2$deviance, m2$deviance - m3$deviance, change, if (significant) 1 + (change >= 0.035) + (change >= 0.07) else 1)
          })
          t(out)
        },
        "own maximum likelihood" = function(d) {
          s <- as.numeric(scale(rowSums(d$x))); g <- d$focal * 1
          out <- sapply(1:3, function(j) {
            y <- d$x[, j]
            ll <- function(X) -optim(rep(0, ncol(X)), function(b) -sum(y * (X %*% b) - log1p(exp(X %*% b))), function(b) -crossprod(X, y - plogis(X %*% b)), method = "BFGS", control = list(reltol = 1e-15))$value
            l0 <- ll(cbind(rep(1, 1200))); l <- c(ll(cbind(1, s)), ll(cbind(1, s, g)), ll(cbind(1, s, g, s * g)))
            r2 <- function(l) (1 - exp(2 * (l0 - l) / 1200)) / (1 - exp(2 * l0 / 1200))
            change <- r2(l[3]) - r2(l[1])
            c(2 * diff(l), change, 1 + (l[3] - l[1] > log(20)) * findInterval(change, c(0.035, 0.07)))
          })
          t(out)
        },
        "difR::difLogistic" = function(d) {
          one <- function(type) difR::difLogistic(d$x, d$group, "focal", type = type, criterion = "LRT")
          both <- one("both"); printed <- grep("^i[123] .*[ABC] +[ABC] *$", capture.output(print(both)), value = TRUE)
          c(one("udif")$Logistik[1:3], one("nudif")$Logistik[1:3], both$deltaR2[1:3], match(sub(".*([ABC]) *$", "\\1", printed), LETTERS))
        }
      ),
      wrong = list(
        "tests both kinds at once and calls it uniform" = function(d) {
          one <- function(type) difR::difLogistic(d$x, d$group, "focal", type = type, criterion = "LRT")
          c(one("both")$Logistik[1:3], one("nudif")$Logistik[1:3], one("both")$deltaR2[1:3], 2, 1, 1)
        },
        "Wald tests, without saying so" = function(d) {
          s <- rowSums(d$x)
          z <- sapply(1:3, function(j) c(summary(glm(d$x[, j] ~ s + d$focal, binomial))$coefficients[3, 3]^2, summary(glm(d$x[, j] ~ s * d$focal, binomial))$coefficients[4, 3]^2))
          c(z[1, ], z[2, ], difR::difLogistic(d$x, d$group, "focal", type = "both", criterion = "LRT")$deltaR2[1:3], 2, 1, 1)
        },
        "no matching on ability" = function(d) {
          u <- sapply(1:3, function(j) { m <- glm(d$x[, j] ~ d$focal, binomial); m$null.deviance - m$deviance })
          c(u, difR::difLogistic(d$x, d$group, "focal", type = "nudif", criterion = "LRT")$Logistik[1:3], rep(0, 3), 2, 1, 1)
        },
        "limits of Zumbo and Thomas (0.13 and 0.26)" = function(d) {
          one <- function(type) difR::difLogistic(d$x, d$group, "focal", type = type, criterion = "LRT")
          change <- one("both")$deltaR2[1:3]
          c(one("udif")$Logistik[1:3], one("nudif")$Logistik[1:3], change, 1 + findInterval(change, c(0.13, 0.26)))
        }
      )
    ),
    list(
      name = "A large difference",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong",
        group = "the group of each person: reference or focal"
      ),
      asks = c(
        r2_change = "change in Nagelkerke's R squared for item i1, for both kinds of DIF together",
        size = "size of DIF for i1 by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C)"
      ),
      data = quote({
        set.seed(13)
        group <- rep(c("reference", "focal"), each = 400)
        theta <- rnorm(800)
        x <- sapply(1:10, function(j) {
          (runif(800) < plogis(1.3 * (theta - (j - 5) / 4 * (j > 1) - 1.6 * (j == 1) * (group == "focal")))) * 1
        })
        colnames(x) <- paste0("i", 1:10)
      }),
      truth = list(r2_change = 0.1612, size = 3),
      within = c(r2_change = 0.001, size = 0.5),
      working = "No calculation by hand: R itself and difR agree. The change is above 0.07, so the difference is large (C). By the limits of Zumbo and Thomas it would be moderate.",
      right = list(
        "stats::glm" = function(d) {
          s <- rowSums(d$x); r2 <- function(m) (1 - exp((m$deviance - m$null.deviance) / 800)) / (1 - exp(-m$null.deviance / 800))
          change <- r2(glm(d$x[, 1] ~ s * d$group, binomial)) - r2(glm(d$x[, 1] ~ s, binomial)); c(change, 1 + (change >= 0.035) + (change >= 0.07))
        },
        "difR::difLogistic" = function(d) {
          both <- difR::difLogistic(d$x, d$group, "focal", criterion = "LRT")
          printed <- grep("^i1 .*[ABC] +[ABC] *$", capture.output(print(both)), value = TRUE)
          c(both$deltaR2[1], match(sub(".*([ABC]) *$", "\\1", printed), LETTERS))
        }
      ),
      wrong = list(
        "limits of Zumbo and Thomas (0.13 and 0.26)" = function(d) {
          change <- difR::difLogistic(d$x, d$group, "focal", criterion = "LRT")$deltaR2[1]; c(change, 1 + findInterval(change, c(0.13, 0.26)))
        },
        "R squared of Cox and Snell" = function(d) {
          s <- rowSums(d$x); r2 <- function(m) 1 - exp((m$deviance - m$null.deviance) / 800)
          change <- r2(glm(d$x[, 1] ~ s * d$group, binomial)) - r2(glm(d$x[, 1] ~ s, binomial)); c(change, 1 + findInterval(change, c(0.035, 0.07)))
        }
      )
    )
  ),
  warnings = c(
    "Say which test is returned: uniform, non-uniform or both.",
    "With many people, tiny differences are significant. Report the change in R squared too.",
    "With non-uniform DIF, the test of uniform DIF alone can miss the item, as for i2 here."
  ),
  decisions = c(
    "Which limits for the change in Nagelkerke's R squared should be the default?" =
      "0.035 and 0.07, by Jodoin and Gierl."
  ),
  sources = c("Swaminathan and Rogers (1990), Journal of Educational Measurement.", "Jodoin and Gierl (2001), Applied Measurement in Education.")
)
