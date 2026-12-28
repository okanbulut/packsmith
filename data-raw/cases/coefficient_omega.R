list(
  method = "coefficient_omega",
  title = "Coefficient omega",
  definition = "Omega total: variance of the total score that comes from the common factors, divided by all of its variance. With one factor: (sum of loadings)^2 / ((sum of loadings)^2 + sum of unique variances). Omega hierarchical counts only the general factor. For items with few categories, the package says whether it uses the scores as they are or polychoric correlations.",
  cases = list(
    list(
      name = "One factor with unequal loadings",
      given = c(
        x = "scores, with people in rows and items in columns"
      ),
      asks = c(
        omega = "omega total, from a model with one factor"
      ),
      data = quote({
        # The covariances in these data are exactly those of the model.
        set.seed(2)
        loadings <- c(0.8, 0.7, 0.6, 0.5)
        covariance <- outer(loadings, loadings)
        diag(covariance) <- 1
        z <- scale(matrix(rnorm(300 * 4), 300), scale = FALSE)
        x <- z %*% solve(chol(cov(z))) %*% chol(covariance)
        colnames(x) <- paste0("i", 1:4)
      }),
      truth = list(omega = 6.76 / 9.02),
      within = 0.002,
      working = "The loadings add up to 2.6, squared 6.76. The unique variances are 0.36, 0.51, 0.64 and 0.75, together 2.26. 6.76 / (6.76 + 2.26) = 0.7494. Alpha would be 0.7421.",
      right = list(
        "own factor analysis" = function(d) {
          f <- function(p) { s <- outer(p[1:4], p[1:4]); diag(s) <- diag(s) + exp(p[5:8]); log(det(s)) + sum(diag(solve(s, cov(d$x)))) }
          p <- optim(c(rep(0.5, 4), rep(-0.5, 4)), f, method = "BFGS", control = list(reltol = 1e-14, maxit = 500))$par
          sum(p[1:4])^2 / (sum(p[1:4])^2 + sum(exp(p[5:8])))
        },
        "lavaan and semTools" = function(d) {
          m <- lavaan::cfa("f =~ i1 + i2 + i3 + i4", as.data.frame(d$x), std.lv = TRUE)
          semTools::compRelSEM(m)
        },
        "MBESS::ci.reliability" = function(d) MBESS::ci.reliability(as.data.frame(d$x), type = "omega", interval.type = "none")$est
      ),
      wrong = list(
        "returns alpha" = function(d) 4 / 3 * (1 - sum(apply(d$x, 2, var)) / var(rowSums(d$x))),
        "loadings of principal components" = function(d) {
          e <- eigen(cor(d$x)); l <- abs(e$vectors[, 1]) * sqrt(e$values[1]); sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
        },
        "squares before adding up" = function(d) sum(d$loadings^2) / (sum(d$loadings^2) + 2.26)
      )
    ),
    list(
      name = "A general factor and three groups of items",
      given = c(
        x = "scores, with people in rows and items in columns",
        group = "the group of each item: A, B or C"
      ),
      asks = c(
        hierarchical = "omega hierarchical: the general factor alone",
        total = "omega total: the general factor and the group factors"
      ),
      only_if = "the package fits a general factor and group factors",
      data = quote({
        # Group factors load 0.9, 0.8 and 0.7 on the general factor.
        set.seed(3)
        on_group <- rep(c(0.8, 0.7, 0.6), 3)
        group <- rep(c("A", "B", "C"), each = 3)
        general <- on_group * rep(c(0.9, 0.8, 0.7), each = 3)
        specific <- on_group * sqrt(1 - rep(c(0.9, 0.8, 0.7), each = 3)^2)
        covariance <- outer(general, general) + outer(specific, specific) * outer(group, group, "==")
        diag(covariance) <- 1
        z <- scale(matrix(rnorm(500 * 9), 500), scale = FALSE)
        x <- z %*% solve(chol(cov(z))) %*% chol(covariance)
        colnames(x) <- paste0("i", 1:9)
      }),
      truth = list(hierarchical = 0.7340, total = 0.8691),
      within = 0.005,
      working = "The general loadings add up to 5.04, squared 25.402. The specific loadings of the three groups add up to 0.915, 1.260 and 1.500, their squares to 4.675. The total score has variance 34.606. 25.402 / 34.606 = 0.7340 and (25.402 + 4.675) / 34.606 = 0.8691.",
      right = list(
        "from the true loadings" = function(d) {
          v <- sum(d$covariance)
          c(sum(d$general)^2, sum(d$general)^2 + sum(tapply(d$specific, d$group, sum)^2)) / v
        },
        "psych::omega" = function(d) { o <- psych::omega(d$x, 3, plot = FALSE); c(o$omega_h, o$omega.tot) },
        "second-order model in lavaan" = function(d) {
          m <- lavaan::cfa("a =~ i1 + i2 + i3\n b =~ i4 + i5 + i6\n c =~ i7 + i8 + i9\n g =~ a + b + c", as.data.frame(d$x), std.lv = TRUE)
          e <- lavaan::lavInspect(m, "est"); s <- lavaan::fitted(m)$cov
          on_g <- e$lambda %*% e$beta[, "g"]
          c(sum(on_g)^2 / sum(s), 1 - sum(diag(e$theta)) / sum(s))
        }
      ),
      wrong = list(
        "one factor for all items" = function(d) {
          l <- factanal(d$x, 1)$loadings; rep(sum(l)^2 / (sum(l)^2 + sum(1 - l^2)), 2)
        },
        "total and hierarchical swapped" = function(d) { o <- psych::omega(d$x, 3, plot = FALSE); c(o$omega.tot, o$omega_h) }
      )
    )
  ),
  warnings = c(
    "Say which omega is returned: total or hierarchical. They answer different questions.",
    "Omega total from one factor is right only if one factor fits. Otherwise the general factor alone accounts for less.",
    "With fewer than three groups of items, omega hierarchical needs an extra assumption."
  ),
  decisions = c(
    "For items with few categories, should omega be based on polychoric correlations, or on the scores as they are?" =
      "No preference. Either will do, but the package has to say which one it uses."
  ),
  sources = "McDonald (1999), Test Theory: A Unified Treatment."
)
