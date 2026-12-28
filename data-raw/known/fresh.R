# New data for judging the packages, and the right numbers for it, without packsmith.
# None of it is in the test cases.
binary <- function(n, a, b, seed, theta = NULL) {
  set.seed(seed)
  if (is.null(theta)) theta <- rnorm(n)
  p <- plogis(sweep(outer(theta, a), 2, a * b))
  x <- matrix(rbinom(length(p), 1, p), nrow(p))
  colnames(x) <- paste0("q", seq_along(a))
  x
}
graded <- function(n, a, b, seed) {
  set.seed(seed)
  theta <- rnorm(n)
  x <- sapply(seq_along(a), function(j) {
    z <- a[j] * theta + rlogis(n)
    1 + rowSums(outer(z, a[j] * b[j, ], ">"))
  })
  colnames(x) <- paste0("q", seq_along(a))
  x
}
quiet <- function(code) {
  utils::capture.output(out <- suppressMessages(suppressWarnings(code)))
  out
}

fresh <- list(
  # Six ordinal items, first complete, then with missing answers.
  "41" = function() {
    x <- graded(240, c(1.2, 0.9, 1.6, 1.1, 0.8, 1.4), matrix(rep(c(-1.2, -0.3, 0.6, 1.5), each = 6), 6), 411)
    alpha <- function(v) ncol(v) / (ncol(v) - 1) * (1 - sum(diag(v)) / sum(v))
    holes <- x
    set.seed(412)
    holes[sample(length(x), 90)] <- NA
    pairs <- cov(holes, use = "pairwise.complete.obs")
    list(
      complete = x, missing = holes,
      alpha = alpha(cov(x)), dropped = sapply(1:6, function(j) alpha(cov(x[, -j]))),
      alpha_missing_pairs = alpha(pairs), dropped_missing_pairs = sapply(1:6, function(j) alpha(pairs[-j, -j])),
      alpha_missing_complete_people = alpha(cov(holes[complete.cases(holes), ]))
    )
  },
  # Nine items with exactly these correlations: a general factor above three others.
  "42" = function() {
    first <- c(0.8, 0.7, 0.6, 0.75, 0.65, 0.7, 0.6, 0.8, 0.7)
    group <- rep(1:3, each = 3)
    above <- c(0.8, 0.6, 0.7)
    general <- first * above[group]
    special <- first * sqrt(1 - above[group]^2)
    r <- outer(general, general) + outer(special, special) * outer(group, group, "==")
    diag(r) <- 1
    set.seed(421)
    z <- matrix(rnorm(600 * 9), 600)
    z <- scale(z) %*% solve(chol(cor(z)))
    x <- z %*% chol(r)
    colnames(x) <- paste0("q", 1:9)
    list(
      x = x, group = group,
      hierarchical = sum(general)^2 / sum(r),
      total = (sum(general)^2 + sum(tapply(special, group, sum)^2)) / sum(r),
      alpha = 9 / 8 * (1 - 9 / sum(r))
    )
  },
  "43" = function() {
    x <- binary(200, c(1, 1.5, 0.7, 1.2, 0.9, 1.1, 1.8, 0.4), c(-2, -1, -0.5, 0, 0.4, 0.9, 1.3, 2), 431)
    holes <- x
    set.seed(432)
    holes[sample(length(x), 100)] <- NA
    total <- rowSums(x)
    list(
      complete = x, missing = holes, difficulty = colMeans(x),
      corrected_r = sapply(1:8, function(j) cor(x[, j], total - x[, j])),
      raw_r = as.vector(cor(x, total)),
      difficulty_missing = colMeans(holes, na.rm = TRUE), difficulty_missing_as_wrong = colMeans(replace(holes, is.na(holes), 0))
    )
  },
  "44" = function() {
    group <- rep(c("reference", "focal"), c(700, 500))
    b <- seq(-1.5, 1.5, length.out = 12)
    set.seed(441)
    theta <- rnorm(1200, ifelse(group == "focal", -0.5, 0))
    x <- rbind(binary(700, rep(1, 12), b, 442, theta[1:700]),
               binary(500, rep(1, 12), b + replace(numeric(12), c(4, 9), c(0.9, 0.45)), 443, theta[701:1200]))
    total <- rowSums(x)
    stats <- t(sapply(1:12, function(j) {
      keep <- total > 0 & total < 12
      tab <- table(factor(group[keep], c("reference", "focal")), factor(x[keep, j], 1:0), total[keep])
      tab <- tab[, , apply(tab, 3, sum) > 1]
      test <- function(correct) unname(mantelhaen.test(tab, correct = correct)$statistic)
      # Classes of ETS, with the variance of Robins, Breslow and Greenland.
      n <- apply(tab, 3, sum)
      r <- tab[1, 1, ] * tab[2, 2, ] / n
      s <- tab[1, 2, ] * tab[2, 1, ] / n
      p <- (tab[1, 1, ] + tab[2, 2, ]) / n
      se <- 2.35 * sqrt(sum(p * r) / (2 * sum(r)^2) + sum(p * s + (1 - p) * r) / (2 * sum(r) * sum(s)) +
                          sum((1 - p) * s) / (2 * sum(s)^2))
      delta <- abs(2.35 * log(sum(r) / sum(s)))
      size <- if (delta < 1 || delta / se < 1.96) 1 else if (delta >= 1.5 && (delta - 1) / se > 1.645) 3 else 2
      c(odds = sum(r) / sum(s), corrected = test(TRUE), uncorrected = test(FALSE), size = size)
    }))
    list(x = x, group = group, odds = stats[, 1], delta = -2.35 * log(stats[, 1]), chi = stats[, 2], chi_uncorrected = stats[, 3], size = c("A", "B", "C")[stats[, 4]])
  },
  "45" = function() {
    group <- rep(c("reference", "focal"), each = 600)
    b <- seq(-1.2, 1.2, length.out = 10)
    set.seed(451)
    theta <- rnorm(1200)
    x <- rbind(binary(600, rep(1.2, 10), b, 452, theta[1:600]),
               binary(600, replace(rep(1.2, 10), 7, 0.4), b + replace(numeric(10), 3, 1.1), 453, theta[601:1200]))
    total <- rowSums(x)
    stats <- t(sapply(1:10, function(j) {
      y <- x[, j]
      f <- factor(group, c("reference", "focal"))
      fits <- list(glm(y ~ total, binomial), glm(y ~ total + f, binomial), glm(y ~ total * f, binomial))
      dev <- sapply(fits, deviance)
      r2 <- function(fit) (1 - exp((fit$deviance - fit$null.deviance) / 1200)) / (1 - exp(-fit$null.deviance / 1200))
      r <- sapply(fits, r2)
      c(uniform = dev[1] - dev[2], nonuniform = dev[2] - dev[3], both = dev[1] - dev[3],
        r2_uniform = r[2] - r[1], r2_nonuniform = r[3] - r[2], r2_both = r[3] - r[1])
    }))
    list(x = x, group = group, stats = stats)
  },
  # One trait six times, then two traits, binary and with four categories.
  "46" = function() {
    one <- lapply(461:466, function(s) binary(700, rep(1.6, 9), seq(-1, 1, length.out = 9), s))
    two <- lapply(471:473, function(s) {
      set.seed(s)
      f <- matrix(rnorm(1400), 700)
      f[, 2] <- 0.3 * f[, 1] + sqrt(1 - 0.09) * f[, 2]
      sapply(1:12, function(j) findInterval(0.7 * f[, (j > 6) + 1] + rnorm(700, 0, sqrt(0.51)), c(-1, 0, 1)))
    })
    list(one = one, two = two, one_ordinal = lapply(481:483, function(s) graded(700, rep(1.5, 9), matrix(rep(c(-1, 0, 1), each = 9), 9), s)))
  },
  "47" = function() {
    x <- binary(900, rep(1.3, 12), c(-1.8, -1.4, -0.9, -0.6, -0.2, 0, 0.3, 0.5, 0.9, 1.1, 1.6, 2), 471)
    m <- quiet(mirt::mirt(x, 1, "Rasch", verbose = FALSE))
    b <- -quiet(mirt::coef(m, simplify = TRUE))$items[, "d"]
    list(x = x, difficulty = unname(b), sd = sqrt(quiet(mirt::coef(m, simplify = TRUE))$cov[1]),
         eap = quiet(mirt::fscores(m, method = "EAP"))[, 1], ml = quiet(mirt::fscores(m, method = "ML"))[, 1],
         wle = quiet(mirt::fscores(m, method = "WLE"))[, 1])
  },
  "48" = function() {
    x <- binary(1600, c(0.7, 1.1, 1.6, 1.3, 0.9, 1.9, 1.2, 0.8, 1.4, 1), c(-1.5, -1, -0.5, -0.2, 0, 0.3, 0.6, 1, 1.2, 1.6), 481)
    m <- quiet(mirt::mirt(x, 1, "2PL", verbose = FALSE))
    k <- quiet(mirt::coef(m, simplify = TRUE, IRTpars = TRUE))$items
    list(x = x, a = unname(k[, "a"]), b = unname(k[, "b"]), eap = quiet(mirt::fscores(m, method = "EAP"))[, 1],
         map = quiet(mirt::fscores(m, method = "MAP"))[, 1])
  },
  # Five categories. In the second data set nobody chose 3 in q4.
  "49" = function() {
    x <- graded(1300, c(1, 1.5, 0.8, 1.9, 1.2, 1.4), cbind(c(-2, -1.6, -2.2, -1.4, -1.8, -1.5), c(-0.8, -0.5, -0.9, -0.4, -0.7, -0.6),
                                                       c(0.3, 0.4, 0.2, 0.5, 0.4, 0.3), c(1.4, 1.3, 1.6, 1.2, 1.5, 1.4)), 491)
    gap <- x
    gap[gap[, 4] == 3, 4] <- 2
    fit <- function(x) {
      k <- quiet(mirt::coef(mirt::mirt(x, 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE))$items
      list(a = unname(k[, 1]), b = unname(k[, -1]))
    }
    renumbered <- gap
    renumbered[, 4] <- match(gap[, 4], sort(unique(gap[, 4])))
    list(x = x, gap = gap, full = fit(x), merged = fit(renumbered))
  },
  # The partial credit model with steps -0.6 and 0.7, wording 0.6, group -0.4, SD 1.1.
  "50" = function() {
    set.seed(501)
    n <- 1500
    group <- rbinom(n, 1, 0.5)
    wording <- rep(0:1, 4)
    theta <- rnorm(n, 0, 1.1)
    x <- sapply(wording, function(w) {
      eta <- theta + 0.6 * w - 0.4 * group
      p <- cbind(1, exp(eta + 0.6), exp(2 * eta - 0.1))
      rowSums(runif(n) * rowSums(p) > t(apply(p, 1, cumsum))[, 1:2])
    })
    colnames(x) <- paste0("q", 1:8)
    # Marginal maximum likelihood by hand, for the model the data came from.
    node <- seq(-6, 6, length.out = 81)
    less <- function(v) {
      w <- dnorm(node, 0, exp(v[5]))
      by_person <- matrix(0, n, 81)
      for (g in 0:1) for (t in 0:1) {
        eta <- node + v[1] * t + v[2] * g
        p <- cbind(0, eta + v[3], 2 * eta + v[3] + v[4])
        p <- p - log(rowSums(exp(p)))
        who <- group == g
        for (j in which(wording == t)) by_person[who, ] <- by_person[who, ] + t(p)[x[who, j] + 1, ]
      }
      -sum(log(exp(by_person) %*% (w / sum(w))))
    }
    best <- optim(c(0.5, -0.3, 0.5, -0.5, 0), less, method = "BFGS")$par
    list(x = x, group = group, wording = wording,
         full = c(wording = best[1], group = best[2], step1 = best[3], step2 = best[4], sd = exp(best[5])))
  }
)
