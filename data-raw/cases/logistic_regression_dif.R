list(
  method = "logistic_regression_dif",
  title = "Logistic regression DIF",
  definition = "Three logistic models of the answer to one item: total score; score and group; score, group and their product. Twice the difference of the log-likelihoods tests uniform DIF (model 2 against 1), non-uniform DIF (3 against 2) or both (3 against 1, 2 degrees of freedom). The effect size is the difference in Nagelkerke's R squared.",
  cases = list(
    list(
      name = "Uniform DIF in item 1, non-uniform in item 2, none in item 3",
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
      truth = c(
        uniform = c(76.4705, 0.2164, 0.6842), nonuniform = c(0.0237, 28.8844, 1.5395),
        r2_change_both = c(0.0612, 0.0243, 0.0018)
      ),
      within = rep(c(0.02, 0.02, 0.001), each = 3),
      working = "No calculation by hand: R itself, a maximum likelihood search written for this and difR agree to four digits. Large values are expected for the uniform test of i1 and the non-uniform test of i2 only.",
      right = list(
        "stats::glm" = function(d) {
          s <- rowSums(d$x); r2 <- function(m) (1 - exp((m$deviance - m$null.deviance) / 1200)) / (1 - exp(-m$null.deviance / 1200))
          out <- sapply(1:3, function(j) {
            m1 <- glm(d$x[, j] ~ s, binomial); m2 <- update(m1, . ~ . + d$focal); m3 <- glm(d$x[, j] ~ s * d$focal, binomial)
            c(m1$deviance - m2$deviance, m2$deviance - m3$deviance, r2(m3) - r2(m1))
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
            c(2 * diff(l), r2(l[3]) - r2(l[1]))
          })
          t(out)
        },
        "difR::difLogistic" = function(d) {
          one <- function(type) difR::difLogistic(d$x, d$group, "focal", type = type, criterion = "LRT")
          c(one("udif")$Logistik[1:3], one("nudif")$Logistik[1:3], one("both")$deltaR2[1:3])
        }
      ),
      wrong = list(
        "tests both kinds at once and calls it uniform" = function(d) {
          one <- function(type) difR::difLogistic(d$x, d$group, "focal", type = type, criterion = "LRT")
          c(one("both")$Logistik[1:3], one("nudif")$Logistik[1:3], one("both")$deltaR2[1:3])
        },
        "Wald tests, without saying so" = function(d) {
          s <- rowSums(d$x)
          z <- sapply(1:3, function(j) c(summary(glm(d$x[, j] ~ s + d$focal, binomial))$coefficients[3, 3]^2, summary(glm(d$x[, j] ~ s * d$focal, binomial))$coefficients[4, 3]^2))
          c(z[1, ], z[2, ], difR::difLogistic(d$x, d$group, "focal", type = "both", criterion = "LRT")$deltaR2[1:3])
        },
        "no matching on ability" = function(d) {
          u <- sapply(1:3, function(j) { m <- glm(d$x[, j] ~ d$focal, binomial); m$null.deviance - m$deviance })
          c(u, difR::difLogistic(d$x, d$group, "focal", type = "nudif", criterion = "LRT")$Logistik[1:3], rep(0, 3))
        }
      )
    )
  ),
  warnings = c(
    "Say which test is returned: uniform, non-uniform or both.",
    "With many people, tiny differences are significant. Report the change in R squared too.",
    "With non-uniform DIF, the test of uniform DIF alone can miss the item, as for i2 here."
  ),
  questions = c(
    "Which limits for the change in Nagelkerke's R squared should be the default: 0.035 and 0.07 (Jodoin and Gierl) or 0.13 and 0.26 (Zumbo and Thomas)? The draft checks the change itself, not the limits."
  ),
  sources = c("Swaminathan and Rogers (1990), Journal of Educational Measurement.", "Jodoin and Gierl (2001), Applied Measurement in Education.")
)
