# Recalculates what the packages in packages/ return, without packsmith: in base R
# where possible, otherwise with a well-known package. The data are simulated here,
# or come with lavaan (22 and 24).
# Usage: Rscript data-raw/thirty/recalculate.R [numbers of requests]
# 15 and 17 are at the end. Request 30 stopped, so it has no package.
wanted <- commandArgs(TRUE)
folder <- "data-raw/thirty/packages"

use <- function(id) {
  path <- list.files(folder, sprintf("^%02d-", id), full.names = TRUE)
  suppressMessages(suppressWarnings(
    pkgload::load_all(path, quiet = TRUE, attach = FALSE, export_all = FALSE)
  ))
  function(f) getExportedValue(read.dcf(file.path(path, "DESCRIPTION"))[1, "Package"], f)
}

same <- function(what, theirs, mine, tolerance = 1e-6) {
  theirs <- as.numeric(unlist(theirs))
  mine <- as.numeric(unlist(mine))
  gap <- if (length(theirs) == length(mine)) max(abs(theirs - mine), na.rm = TRUE) else NA
  ok <- !is.na(gap) && gap <= tolerance && identical(is.na(theirs), is.na(mine))
  cat(sprintf("  %-48s %s (largest difference %.2g)\n", what, if (ok) "agrees" else "DIFFERS", gap))
}

recalculate <- function(id, code) {
  if (length(wanted) && !id %in% wanted) return(invisible())
  cat("#", id, "\n")
  tryCatch(eval(substitute(code), new.env(parent = globalenv())), error = function(e) {
    cat("  ERROR", conditionMessage(e), "\n")
  })
  invisible()
}

# Answers to items with slopes a, difficulties b and guessing c.
twopl <- function(n, a, b, seed, c = 0) {
  set.seed(seed)
  theta <- rnorm(n)
  p <- c + (1 - c) * plogis(sweep(outer(theta, a), 2, a * b))
  x <- (matrix(runif(length(p)), n) < p) * 1L
  colnames(x) <- paste0("i", seq_along(a))
  list(x = x, theta = theta)
}

nagelkerke <- function(y, model) {
  n <- length(y)
  none <- deviance(glm(y ~ 1, family = binomial))
  (1 - exp((deviance(model) - none) / n)) / (1 - exp(-none / n))
}

# 1. Classical item analysis for a multiple-choice test: difficulty, upper-lower discrimination index and corrected point-biserial for each item, with a flag for weak items
recalculate(1, {
    f <- use(1)("analyze_items")
    set.seed(1)
    th <- rnorm(200)
    s <- sapply(seq(-1.5, 1.5, length.out = 8), function(b) (runif(200) < plogis(1.2 * 
        (th - b))) * 1)
    s[, 8] <- rbinom(200, 1, 0.3)
    r <- ifelse(s == 1, "A", "B")
    o <- f(r, rep("A", 8))
    print(o, digits = 3)
    tot <- rowSums(s)
    same("difficulty", o$difficulty, colMeans(s))
    same("corrected point-biserial", o$point_biserial, sapply(1:8, function(j) cor(s[, 
        j], tot - s[, j])))
    n <- round(0.27 * 200)
    k <- order(tot)
    same("upper-lower index (first cut)", o$upper_lower, colMeans(s[rev(k)[1:n], 
        ]) - colMeans(s[k[1:n], ]), 0.06)
})

# 2. Distractor analysis: for each item, the proportion of students choosing each option by total score group, with a plot
recalculate(2, {
    f <- use(2)("distractor_analysis")
    set.seed(1)
    key <- c("A", "B", "C", "D", "A")
    r <- as.data.frame(sapply(key, function(k) ifelse(runif(300) < 0.5, k, sample(LETTERS[1:4], 
        300, TRUE))))
    names(r) <- paste0("q", 1:5)
    pdf(NULL)
    o <- f(r, key = key, n_groups = 3)
    dev.off()
    s <- rowSums(sapply(1:5, function(j) r[[j]] == key[j]))
    print(o$groups)
    p <- o$proportions
    mine <- mapply(function(i, g, x) {
        b <- o$groups[o$groups$group == g, ]
        m <- s >= b$min_score & s <= b$max_score
        mean(r[[i]][m] == x)
    }, as.character(p$item), p$group, as.character(p$option))
    same("proportions", p$proportion, mine)
    same("group sizes add up", sum(o$groups$n_students), 300)
})

# 3. Standard error of measurement from the reliability of a test, and a confidence interval for each person's true score
recalculate(3, {
    f <- use(3)("true_score_ci")
    set.seed(2)
    x <- c(rnorm(50, 100, 15), NA)
    o <- f(x, 0.84)
    sem <- sd(x, na.rm = TRUE) * sqrt(0.16)
    same("SEM", o$sem[1:50], rep(sem, 50))
    same("interval", c(o$lower, o$upper), c(x - qnorm(0.975) * sem, x + qnorm(0.975) * 
        sem))
})

# 4. Split-half reliability averaged over many random splits, with the Spearman-Brown correction
recalculate(4, {
    f <- use(4)("average_split_half")
    set.seed(3)
    th <- rnorm(300)
    x <- sapply(1:8, function(j) th + rnorm(300))
    h <- combn(8, 4)
    h <- h[, h[1, ] == 1]
    r <- apply(h, 2, function(i) cor(rowSums(x[, i]), rowSums(x[, -i])))
    same("average of all 35 splits", f(x)$reliability, mean(2 * r/(1 + r)), 
        0.001)
    y <- sapply(1:20, function(j) th + rnorm(300, 0, 2))
    r2 <- replicate(20000, {
        i <- sample(20, 10)
        cor(rowSums(y[, i]), rowSums(y[, -i]))
    })
    same("20 items, random splits", f(y)$reliability, mean(2 * r2/(1 + r2)), 
        0.002)
})

# 5. Score a Likert questionnaire with reverse-coded items and subscales, prorate missing items, and report alpha for each subscale
recalculate(5, {
    f <- use(5)("score_subscales")
    set.seed(5)
    th <- rnorm(200)
    x <- as.data.frame(sapply(1:8, function(j) pmin(5, pmax(1, round(3 + th + 
        rnorm(200))))))
    names(x) <- paste0("i", 1:8)
    x$i2 <- 6 - x$i2
    full <- x
    for (j in 1:8) x[sample(200, 10), j] <- NA
    sub <- list(A = paste0("i", 1:4), B = paste0("i", 5:8))
    o <- f(x, sub, reverse = "i2", minimum = c(i2 = 1), maximum = c(i2 = 5))
    str(o, 1)
    y <- x
    y$i2 <- 6 - y$i2
    for (s in names(sub)) same(paste("prorated total", s), unname(o[[1]][[s]]), 
        unname(rowMeans(y[sub[[s]]], na.rm = TRUE) * 4))
    al <- function(d) {
        v <- cov(d, use = "pairwise.complete.obs")
        k <- ncol(d)
        k/(k - 1) * (1 - sum(diag(v))/sum(v))
    }
    same("alpha", o[[2]]$alpha, sapply(sub, function(s) al(y[s])))
})

# 6. Norms table that converts raw scores to percentile ranks, z scores, T scores and stanines
recalculate(6, {
    f <- use(6)("norms_table")
    set.seed(6)
    x <- c(rbinom(300, 40, 0.6), NA)
    o <- f(x)
    x <- x[!is.na(x)]
    u <- sort(unique(x))
    pr <- sapply(u, function(v) 100 * (mean(x < v) + mean(x == v)/2))
    z <- (u - mean(x))/sd(x)
    same("percentile ranks", if (max(o$percentile_rank) <= 1) 
        100 * o$percentile_rank
    else o$percentile_rank, pr)
    same("z scores", o$z_score, z)
    same("T scores", o$t_score, 50 + 10 * z)
    same("stanines from z", o$stanine, findInterval(z, seq(-1.75, 1.75, 0.5)) + 
        1)
})

# 7. Reliable change index for pre and post scores, classifying people as improved, unchanged or deteriorated
recalculate(7, {
    f <- use(7)("reliable_change")
    set.seed(7)
    a <- rnorm(100, 50, 10)
    b <- a + rnorm(100, 5, 9)
    o <- f(a, b, 0.8)
    se <- sd(a) * sqrt(2 * 0.2)
    r <- (b - a)/se
    same("standard error of the difference", unique(o$standard_error_difference), 
        se)
    same("RCI", o$rci, r)
    print(table(o$classification, cut(r, c(-Inf, -1.959964, 1.959964, Inf))))
})

# 8. Test-retest reliability with the intraclass correlation and its confidence interval, plus a Bland-Altman plot
recalculate(8, {
    f <- use(8)("test_retest")
    set.seed(8)
    t <- rnorm(60, 100, 15)
    a <- t + rnorm(60, 0, 6)
    b <- t + 2 + rnorm(60, 0, 6)
    b[3] <- NA
    pdf(NULL)
    o <- f(a, b)
    dev.off()
    str(o)
    ok <- !is.na(b)
    y <- cbind(a, b)[ok, ]
    n <- nrow(y)
    k <- 2
    g <- mean(y)
    msr <- k * sum((rowMeans(y) - g)^2)/(n - 1)
    msc <- n * sum((colMeans(y) - g)^2)/(k - 1)
    mse <- sum((y - outer(rowMeans(y), rep(1, k)) - outer(rep(1, n), colMeans(y)) + 
        g)^2)/((n - 1) * (k - 1))
    icc <- (msr - mse)/(msr + (k - 1) * mse + k * (msc - mse)/n)
    d <- y[, 1] - y[, 2]
    num <- unlist(rapply(o, as.numeric, how = "unlist", classes = c("numeric", 
        "integer")))
    near <- function(v) min(abs(num - v))
    cat("  nearest returned value to ICC(2,1):", near(icc), " mean difference:", 
        near(mean(d)), " limits:", near(mean(d) - 1.96 * sd(d)), near(mean(d) + 
            1.96 * sd(d)), "\n")
})

# 9. Agreement between two raters: percent agreement, Cohen's kappa and weighted kappa with confidence intervals
recalculate(9, {
    f <- use(9)("rater_agreement")
    set.seed(9)
    a <- sample(1:4, 150, TRUE, c(0.2, 0.3, 0.3, 0.2))
    b <- ifelse(runif(150) < 0.6, a, sample(1:4, 150, TRUE))
    o <- f(cbind(a, b), 1:4)
    print(o, digits = 4)
    ka <- function(w) {
        p <- table(factor(a, 1:4), factor(b, 1:4))/150
        e <- outer(rowSums(p), colSums(p))
        (sum(w * p) - sum(w * e))/(1 - sum(w * e))
    }
    same("percent agreement", o$estimate[1], 100 * mean(a == b))
    same("percent interval", c(o$lower[1], o$upper[1]), 100 * binom.test(sum(a == 
        b), 150)$conf.int)
    same("kappa", o$estimate[2], ka(diag(4)))
    same("weighted kappa", o$estimate[3], ka(1 - outer(1:4, 1:4, "-")^2/9))
    se <- function(w) {
        p <- table(factor(a, 1:4), factor(b, 1:4))/150
        r <- rowSums(p)
        c <- colSums(p)
        po <- sum(w * p)
        pe <- sum(w * outer(r, c))
        wr <- as.vector(w %*% c)
        wc <- as.vector(t(w) %*% r)
        sqrt((sum(p * (w * (1 - pe) - outer(wr, wc, "+") * (1 - po))^2) - (po * 
            pe - 2 * pe + po)^2)/(150 * (1 - pe)^4))
    }
    same("kappa interval", c(o$lower[2], o$upper[2]), ka(diag(4)) + c(-1, 1) * 
        qnorm(0.975) * se(diag(4)), 0.001)
    w <- 1 - outer(1:4, 1:4, "-")^2/9
    same("weighted kappa interval", c(o$lower[3], o$upper[3]), ka(w) + c(-1, 
        1) * qnorm(0.975) * se(w), 0.001)
})

# 10. Krippendorff's alpha for several raters with missing ratings, with a bootstrap confidence interval
recalculate(10, {
    f <- use(10)("rater_alpha")
    set.seed(10)
    tr <- sample(1:5, 60, TRUE)
    x <- sapply(1:3, function(j) pmin(5, pmax(1, tr + sample(-1:1, 60, TRUE))))
    x[cbind(1:10, rep(1:3, length.out = 10))] <- NA
    ka <- function(x, del) {
        x <- x[rowSums(!is.na(x)) > 1, ]
        v <- sort(unique(x[!is.na(x)]))
        o <- matrix(0, length(v), length(v))
        for (i in seq_len(nrow(x))) {
            n <- table(factor(x[i, ], v))
            o <- o + (outer(n, n) - diag(as.vector(n)))/(sum(n) - 1)
        }
        nc <- rowSums(o)
        d <- outer(v, v, del)
        1 - (sum(nc) - 1) * sum(o * d)/sum(outer(nc, nc) * d)
    }
    same("alpha, nominal", f(x, "nominal", n_boot = 5)$alpha, ka(x, function(a, 
        b) (a != b) * 1))
    set.seed(1)
    o <- f(x, "interval", n_boot = 300)
    same("alpha, interval", o$alpha, ka(x, function(a, b) (a - b)^2))
    set.seed(2)
    b <- replicate(1000, ka(x[sample(60, 60, TRUE), ], function(a, b) (a - b)^2))
    same("bootstrap interval (random)", c(o$lower, o$upper), quantile(b, c(0.025, 
        0.975)), 0.05)
})

# 11. Generalizability theory for a persons by raters by tasks design: variance components, and a D study for different numbers of raters and tasks
recalculate(11, {
    u <- use(11)
    set.seed(1)
    np <- 30
    nr <- 4
    nt <- 5
    d <- expand.grid(p = 1:np, r = 1:nr, t = 1:nt)
    d$y <- 50 + rnorm(np, 0, 4)[d$p] + rnorm(nr, 0, 1.5)[d$r] + rnorm(nt, 0, 
        2)[d$t] + rnorm(np * nr, 0, 1.2)[d$p + np * (d$r - 1)] + rnorm(np * 
        nt, 0, 2)[d$p + np * (d$t - 1)] + rnorm(nr * nt, 0, 0.8)[d$r + nr * 
        (d$t - 1)] + rnorm(nrow(d), 0, 2.5)
    g <- u("g_study")(d, "p", "r", "t", "y")
    str(g, 1)
    vc <- g[[1]]
    print(vc)
    a <- anova(lm(y ~ (factor(p) + factor(r) + factor(t))^2, d))[["Mean Sq"]]
    names(a) <- c("p", "r", "t", "pr", "pt", "rt", "e")
    v <- c(p = (a[["p"]] - a[["pr"]] - a[["pt"]] + a[["e"]])/(nr * nt), r = (a[["r"]] - 
        a[["pr"]] - a[["rt"]] + a[["e"]])/(np * nt), t = (a[["t"]] - a[["pt"]] - 
        a[["rt"]] + a[["e"]])/(np * nr), pr = (a[["pr"]] - a[["e"]])/nt, pt = (a[["pt"]] - 
        a[["e"]])/nr, rt = (a[["rt"]] - a[["e"]])/np, e = a[["e"]])
    print(v)
    same("variance components (REML against ANOVA)", vc[c("person", "rater", 
        "task", "person_rater", "person_task", "rater_task", "residual")], v, 
        0.001)
    o <- u("d_study")(g, c(1, 2, 4), c(3, 6))
    print(o, digits = 4)
    r <- o[[grep("rater", names(o))[1]]]
    t <- o[[grep("task", names(o))[1]]]
    rel <- v["pr"]/r + v["pt"]/t + v["e"]/(r * t)
    ab <- rel + v["r"]/r + v["t"]/t + v["rt"]/(r * t)
    same("generalizability", o[[grep("general", names(o))]], v["p"]/(v["p"] + 
        rel), 1e-04)
    same("dependability", o[[grep("depend", names(o))]], v["p"]/(v["p"] + ab), 
        1e-04)
})

# 12. Fit 1PL, 2PL and 3PL models to test data, compare them with AIC, BIC and likelihood ratio tests, and give the item parameters of the best one
recalculate(12, {
    d <- twopl(1500, c(0.8, 1.2, 1.6, 1, 1.4, 0.9, 1.8, 1.1), c(-1.5, -1, -0.5, 
        0, 0.3, 0.6, 1, 1.4), 12)
    f <- use(12)("compare_pl_models")
    o <- f(d$x)
    str(o, 2, give.attr = FALSE)
    m <- lapply(c("Rasch", "2PL", "3PL"), function(k) mirt::mirt(d$x, 1, k, 
        verbose = FALSE, technical = list(NCYCLES = 3000)))
    ll <- sapply(m, mirt::extract.mirt, "logLik")
    k <- c(9, 16, 24)
    print(rbind(logLik = ll, AIC = -2 * ll + 2 * k, BIC = -2 * ll + log(1500) * 
        k))
    cat("  best by BIC (mirt):", c("1PL", "2PL", "3PL")[which.min(-2 * ll + 
        log(1500) * k)], "\n")
    num <- o$comparison
    same("log-likelihood 1PL and 2PL", num$log_likelihood[1:2], ll[1:2], 0.05)
    same("log-likelihood 3PL", num$log_likelihood[3], ll[3], 0.5)
    same("BIC 1PL and 2PL", num$BIC[1:2], (-2 * ll + log(1500) * k)[1:2], 0.1)
})

# 13. Graded response model for Likert items, with item and test information plots
recalculate(13, {
    f <- use(13)("fit_plot_grm")
    set.seed(13)
    a <- c(1, 1.5, 2, 0.9, 1.3)
    b <- rbind(c(-1.5, 0, 1), c(-1, 0.2, 1.4), c(-0.8, 0.1, 0.9), c(-2, -0.5, 
        1.2), c(-1, 0.5, 1.6))
    th <- rnorm(1200)
    x <- sapply(1:5, function(j) {
        u <- runif(1200)
        1 + rowSums(u < plogis(a[j] * outer(th, b[j, ], "-")))
    })
    colnames(x) <- paste0("i", 1:5)
    pdf(NULL)
    g <- c(-2, -1, 0, 1, 2)
    o <- f(x, theta = g)
    dev.off()
    m <- mirt::mirt(x, 1, "graded", verbose = FALSE)
    p <- mirt::coef(m, IRTpars = TRUE, simplify = TRUE)$items
    q <- o$parameters
    same("discrimination", tapply(q$discrimination, q$item, mean)[rownames(p)], 
        p[, "a"], 0.03)
    same("thresholds", q$threshold, as.vector(t(p[, -1])), 0.03)
    mine <- sapply(1:5, function(j) mirt::iteminfo(mirt::extract.item(m, j), 
        g))
    same("item information", o$item_information$information, mine, 0.02)
    same("test information", o$test_information$information, rowSums(mine), 
        0.05)
})

# 14. Score new respondents with EAP when I already have 2PL item parameters
recalculate(14, {
    f <- use(14)("score_eap_2pl")
    d <- twopl(200, c(0.8, 1.2, 1.6, 1, 1.4, 0.7), c(-1.5, -0.7, 0, 0.4, 1, 
        1.6), 14)
    x <- d$x
    x[sample(length(x), 60)] <- NA
    it <- data.frame(a = c(0.8, 1.2, 1.6, 1, 1.4, 0.7), b = c(-1.5, -0.7, 0, 
        0.4, 1, 1.6))
    trap <- function(g, y) sum(diff(g) * (head(y, -1) + tail(y, -1))/2)
    eap <- function(x, m, s, D, g) apply(x, 1, function(r) {
        l <- dnorm(g, m, s)
        for (j in which(!is.na(r))) {
            p <- plogis(D * it$a[j] * (g - it$b[j]))
            l <- l * if (r[j] == 1) 
                p
            else 1 - p
        }
        trap(g, g * l)/trap(g, l)
    })
    same("EAP, default grid, trapezoid rule", f(x, it), eap(x, 0, 1, 1, seq(-4, 
        4, length.out = 33)))
    same("EAP, other prior, D = 1.7, trapezoid rule", f(x, it, 0.3, 1.2, 1.7, 
        nqp = 61), eap(x, 0.3, 1.2, 1.7, seq(-4, 4, length.out = 61)))
})

# 16. Infit and outfit mean squares for the items of a Rasch model, with flags for misfit
recalculate(16, {
    f <- use(16)("item_fit_flags")
    d <- twopl(600, rep(1, 12), seq(-1.5, 1.5, length.out = 12), 16)
    o <- suppressWarnings(f(d$x))
    x <- d$x
    s <- rowSums(x)
    x <- x[s > 0 & s < 12, ]
    n <- nrow(x)
    s <- rowSums(x)
    b <- rep(0, 12)
    th <- qlogis(s/12)
    for (i in 1:500) {
        p <- plogis(outer(th, b, "-"))
        th <- th + (s - rowSums(p))/rowSums(p * (1 - p))
        p <- plogis(outer(th, b, "-"))
        b <- b - (colSums(x) - colSums(p))/colSums(p * (1 - p))
        b <- b - mean(b)
    }
    p <- plogis(outer(th, b, "-"))
    w <- p * (1 - p)
    e <- (x - p)^2
    same("infit", o$infit, colSums(e)/colSums(w), 6e-04)
    same("outfit", o$outfit, colMeans(e/w), 6e-04)
})

# 18. Mokken scale analysis with Loevinger's H for each item and the whole scale
recalculate(18, {
    f <- use(18)("scalability_h")
    d <- twopl(400, c(1, 1.5, 2, 1.2, 1.8), c(-1, -0.5, 0, 0.5, 1), 18)
    o <- f(d$x)
    x <- d$x
    p <- colMeans(x)
    k <- 5
    cv <- cov(x) * 399/400
    mx <- outer(p, p, function(a, b) pmin(a, b) - a * b)
    diag(cv) <- diag(mx) <- 0
    same("item H", o$item_h, rowSums(cv)/rowSums(mx), 5e-04)
    same("scale H", o$scale_h, sum(cv)/sum(mx), 5e-04)
})

# 19. Person fit with the standardized log-likelihood statistic lz for right/wrong items, flagging unusual respondents
recalculate(19, {
    f <- use(19)("person_lz")
    it <- data.frame(item = paste0("i", 1:8), model = "2PL", a = c(0.8, 1.2, 
        1.6, 1, 1.4, 0.7, 1.1, 1.3), b = seq(-1.5, 1.5, length.out = 8))
    it$discrimination <- it$a
    it$difficulty <- it$b
    it$guessing <- 0
    d <- twopl(200, it$a, it$b, 19)
    x <- d$x
    x[1:10, 2] <- NA
    o <- f(x, it, d$theta, model = "2PL")
    p <- plogis(sweep(outer(d$theta, it$a), 2, it$a * it$b))
    p[is.na(x)] <- NA
    l0 <- rowSums(x * log(p) + (1 - x) * log(1 - p), na.rm = TRUE)
    e <- rowSums(p * log(p) + (1 - p) * log(1 - p), na.rm = TRUE)
    v <- rowSums(p * (1 - p) * qlogis(p)^2, na.rm = TRUE)
    lz <- (l0 - e)/sqrt(v)
    same("lz", o$lz, lz, 6e-04)
    same("flags", o$flagged, lz < -1.96)
})

# 20. Put two test forms with common items on the same 2PL scale with the Stocking-Lord method
recalculate(20, {
    f <- use(20)("link_forms")
    r <- data.frame(item = c("i1", "i2", "i3", "i4", "i5", "ref_only"), a = c(0.75, 
        1.05, 1.35, 0.9, 1.55, 1.1), b = c(-1.5, -0.7, 0.1, 0.85, 1.6, 0.4))
    n <- data.frame(item = c("i1", "i2", "i3", "i4", "i5", "new_only"), a = c(0.91, 
        1.25, 1.64, 1.07, 1.87, 1.32), b = c(-1.58, -0.92, -0.23, 0.44, 1.09, 
        0.7))
    g <- seq(-3, 3, length.out = 61)
    tcc <- function(t, a, b) rowSums(plogis(sweep(outer(t, a), 2, a * b)))
    sl <- function(w) {
        o <- optim(c(1, 0), function(q) {
            d <- tcc(g, r$a[1:5], r$b[1:5]) - tcc(g, n$a[1:5]/q[1], q[1] * n$b[1:5] + 
                q[2])
            sum(w * d^2)
        }, control = list(reltol = 1e-14, maxit = 5000))
        o$par
    }
    o <- f(r, n, g)
    same("A and B (my own optimisation)", c(o$A, o$B), sl(dnorm(g)), 0.001)
    cat("  equal weights would give:", round(sl(rep(1, 61)), 3), "\n")
    e <- eyeprocess::equate_irt_scales(r, n, method = "stocking-lord", theta_grid = g)
    cat("  eyeprocess gives:", round(c(e$A, e$B), 3), "\n")
    q <- c(1.25, 0.4)
    m <- r
    m$a <- r$a * q[1]
    m$b <- (r$b - q[2])/q[1]
    z <- f(r, m)
    same("known constants recovered", c(z$A, z$B), q, 0.001)
})

# 21. DIF with logistic regression, uniform and non-uniform, with the change in Nagelkerke R squared and a correction for multiple testing
recalculate(21, {
    f <- use(21)("logistic_dif")
    d <- twopl(800, c(0.8, 1.2, 1.6, 1, 1.4, 0.7), c(-1.5, -0.7, 0, 0.4, 1, 
        1.6), 21)
    g <- rep(c("r", "f"), each = 400)
    x <- d$x
    x[g == "f", 3] <- rbinom(400, 1, plogis(1.2 * (d$theta[401:800] - 0.9)))
    o <- f(x, g, "f")
    s <- rowSums(x)
    G <- (g == "f") * 1
    r <- t(sapply(1:6, function(j) {
        y <- x[, j]
        m1 <- glm(y ~ s, binomial)
        m2 <- glm(y ~ s + G, binomial)
        m3 <- glm(y ~ s * G, binomial)
        c(deviance(m1) - deviance(m2), deviance(m2) - deviance(m3), deviance(m1) - 
            deviance(m3), nagelkerke(y, m2) - nagelkerke(y, m1), nagelkerke(y, m3) - nagelkerke(y, m2), 
            nagelkerke(y, m3) - nagelkerke(y, m1))
    }))
    num <- as.matrix(o[sapply(o, is.numeric)])
    for (k in 1:6) {
        v <- r[, k]
        h <- which.min(apply(num, 2, function(c) max(abs(c - v))))
        cat(sprintf("  %-16s nearest column %-28s largest difference %.2g\n", 
            c("uniform LR", "non-uniform LR", "overall LR", "uniform dR2", "non-uniform dR2", 
                "overall dR2")[k], colnames(num)[h], max(abs(num[, h] - v))))
    }
})

# 22. Measurement invariance across groups: configural, metric and scalar models, with the changes in CFI and RMSEA in one table
recalculate(22, {
    f <- use(22)("measurement_invariance")
    h <- lavaan::HolzingerSwineford1939
    md <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9"
    h$x2[1:20] <- NA
    o <- f(h, md, "school")
    print(o, digits = 4)
    m <- lapply(list("", "loadings", c("loadings", "intercepts")), function(e) lavaan::cfa(md, 
        h, group = "school", missing = "fiml", std.lv = TRUE, group.equal = if (e[1] == 
            "") 
            character()
        else e))
    ix <- sapply(m, lavaan::fitMeasures, c("cfi", "rmsea", "chisq", "df"))
    same("CFI (other identification)", o$cfi, ix[1, ], 1e-04)
    same("RMSEA", o$rmsea, ix[2, ], 1e-04)
    bl <- lavaan::fitMeasures(m[[1]], c("baseline.chisq", "baseline.df"))
    same("CFI by hand from chi-square", o$cfi, 1 - pmax(ix[3, ] - ix[4, ], 0)/(bl[1] - 
        bl[2]), 1e-04)
    same("RMSEA by hand", o$rmsea, sqrt(2) * sqrt(pmax(ix[3, ] - ix[4, ], 0)/(ix[4, 
        ] * nrow(h))), 0.001)
    d <- DMAR::measurement_invariance(h, md, "school", levels = c("configural", 
        "metric", "scalar"), estimator = "ML", missing = "fiml")
    print(as.data.frame(d)[, intersect(names(d), c("level", "cfi", "rmsea", 
        "chisq", "df"))], digits = 4)
    b <- grep("cfa|robust|scaled|effect|MLR", deparse(DMAR::measurement_invariance), 
        value = TRUE)
    cat(head(b, 14), sep = "\n")
})

# 23. Parallel analysis with polychoric correlations to decide on the number of factors, with a scree plot
recalculate(23, {
    f <- use(23)("ordinal_parallel")
    set.seed(23)
    th <- MASS::mvrnorm(500, c(0, 0), matrix(c(1, 0.3, 0.3, 1), 2))
    x <- sapply(1:8, function(j) as.integer(cut(0.75 * th[, if (j <= 4) 1 else 2] + 
        rnorm(500, 0, 0.66), c(-Inf, -1, 0, 1, Inf))))
    pdf(NULL)
    set.seed(1)
    o <- suppressMessages(f(x, iterations = 20))
    dev.off()
    cat("  suggested factors:", o$n_factors, "(two were simulated)\n")
    R <- lavaan::lavCor(as.data.frame(x), ordered = paste0("V", 1:8))
    R <- unclass(R)
    ev <- eigen(R - diag(1 - 1:8 * 0 - (psych::fa(R, 1, fm = "minres")$communality)))$values
    same("observed factor eigenvalues", o$scree$observed, ev, 0.02)
    set.seed(2)
    sim <- replicate(20, {
        z <- apply(x, 2, sample)
        Rz <- suppressWarnings(unclass(lavaan::lavCor(as.data.frame(z), ordered = paste0("V", 
            1:8))))
        eigen(Rz - diag(1 - psych::fa(Rz, 1, fm = "minres")$communality))$values
    })
    q <- apply(sim, 1, quantile, 0.95)
    cat("  factors above the 95th percentile of shuffled data, own calculation:", 
        which(ev < q)[1] - 1, "\n")
})

# 24. Confirmatory factor analysis that reports the fit indices, standardized loadings, average variance extracted and composite reliability
recalculate(24, {
    f <- use(24)("report_cfa")
    h <- lavaan::HolzingerSwineford1939
    md <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9"
    o <- f(h, md)
    print(o$fit_indices)
    print(head(o$loadings, 3))
    print(o$factors)
    X <- as.matrix(h[paste0("x", 1:9)])
    n <- nrow(X)
    S <- cov(X) * (n - 1)/n
    im <- function(q) {
        L <- matrix(0, 9, 3)
        L[cbind(1:9, rep(1:3, each = 3))] <- q[1:9]
        P <- diag(3)
        P[lower.tri(P)] <- q[10:12]
        P[upper.tri(P)] <- t(P)[upper.tri(P)]
        L %*% P %*% t(L) + diag(exp(q[13:21]))
    }
    ml <- function(q) {
        M <- im(q)
        d <- determinant(M)
        if (d$sign < 0) 
            return(1e+06)
        as.numeric(d$modulus) + sum(diag(solve(M, S))) - as.numeric(determinant(S)$modulus) - 
            9
    }
    z <- optim(c(rep(0.8, 9), 0.3, 0.3, 0.3, rep(-0.5, 9)), ml, method = "BFGS", 
        control = list(maxit = 2000, reltol = 1e-14))
    L <- abs(z$par[1:9])
    th <- exp(z$par[13:21])
    sl <- L/sqrt(L^2 + th)
    chi <- n * z$value
    num <- o$loadings[sapply(o$loadings, is.numeric)]
    hit <- names(num)[sapply(num, function(v) max(abs(v - sl)) < 0.001)]
    cat("  my own ML estimate of the standardized loadings is in column:", hit, 
        "\n")
    b0 <- -n * as.numeric(determinant(cov2cor(S))$modulus)
    cat("  mine: chisq", round(chi, 3), "CFI", round(1 - (chi - 24)/(b0 - 36), 
        4), "RMSEA", round(sqrt((chi - 24)/(24 * n)), 4), "\n")
    k <- rep(1:3, each = 3)
    same("AVE, mean squared standardized loading", o$factors[[grep("ave", names(o$factors), 
        ignore.case = TRUE)[1]]], tapply(sl^2, k, mean), 0.001)
    same("composite reliability", o$factors[[grep("reli|cr$|omega", names(o$factors), 
        ignore.case = TRUE)[1]]], tapply(L, k, sum)^2/(tapply(L, k, sum)^2 + 
        tapply(th, k, sum)), 0.001)
})

# 25. Angoff standard setting: cut score from the judges' ratings, its standard error, and how consistent each judge is
recalculate(25, {
    f <- use(25)("angoff_panel")
    set.seed(25)
    x <- matrix(round(runif(96, 0.2, 0.95), 2), 8, 12)
    x[2, 3] <- NA
    o <- f(x)
    str(o)
    ok <- complete.cases(x)
    same("cut score as mean of complete judges' sums", o$cut_score, mean(rowSums(x[ok, 
        ])), 1e-08)
    same("standard error over complete judges", o$standard_error, sd(rowSums(x[ok, 
        ]))/sqrt(sum(ok)))
    r <- t(sapply(1:8, function(j) {
        m <- colMeans(x[-j, ], na.rm = TRUE)
        k <- !is.na(x[j, ])
        c(cor(x[j, k], m[k]), sqrt(mean((x[j, k] - m[k])^2)))
    }))
    same("judge correlations", o$judges$correlation, r[, 1])
    same("judge RMSE", o$judges$rmse, r[, 2])
})

# 26. Classification accuracy for a cut score with Rudner's method, from ability estimates and their standard errors
recalculate(26, {
    f <- use(26)("rudner_accuracy")
    print(args(f))
    set.seed(26)
    th <- rnorm(200)
    se <- runif(200, 0.2, 0.5)
    o <- f(th, se, 0.3)
    p <- pnorm((0.3 - th)/se)
    same("mean accuracy", o, mean(ifelse(th >= 0.3, 1 - p, p)))
})

# 27. ROC analysis for a screening questionnaire: AUC, the best cutoff by Youden's index, and its sensitivity and specificity
recalculate(27, {
    f <- use(27)("screen_roc")
    set.seed(27)
    y <- rbinom(300, 1, 0.3)
    s <- round(rnorm(300, 10 + 3 * y, 3))
    o <- f(s, y)
    print(o)
    w <- wilcox.test(s[y == 1], s[y == 0], exact = FALSE)$statistic/(sum(y) * 
        sum(1 - y))
    same("AUC from rank sums", o$auc[1], w)
    cut <- sort(unique(s))
    cut <- (head(cut, -1) + tail(cut, -1))/2
    j <- sapply(cut, function(k) mean(s[y == 1] >= k) + mean(s[y == 0] < k) - 
        1)
    same("best cutoff", o$cutoff, cut[abs(j - max(j)) < 1e-12])
    same("Youden index", o$youden[1], max(j))
    same("sensitivity and specificity", c(o$sensitivity[1], o$specificity[1]), 
        c(mean(s[y == 1] >= o$cutoff[1]), mean(s[y == 0] < o$cutoff[1])))
})

# 28. Flag rapid guessing with a threshold of 10 percent of each item's mean response time, and compute response time effort for each student
recalculate(28, {
    f <- use(28)("response_time_effort")
    set.seed(28)
    x <- matrix(rlnorm(600, 3, 0.5), 60, 10)
    x[sample(600, 50)] <- 0.5
    x[sample(600, 15)] <- NA
    o <- f(x)
    m <- apply(x, 2, function(v) sum(v, na.rm = TRUE)/sum(!is.na(v)))
    r <- t(t(x) < 0.1 * m)
    same("item means", o$item_mean, m)
    same("thresholds", o$threshold, 0.1 * m)
    same("flags", o$rapid_guess, r)
    same("effort", o$effort, 1 - rowSums(r, na.rm = TRUE)/rowSums(!is.na(r)))
})

# 29. Cognitive diagnosis: fit a DINA model with my Q-matrix and report who has mastered which skill
recalculate(29, {
    f <- use(29)("fit_dina")
    set.seed(29)
    q <- rbind(diag(3), diag(3), diag(3), c(1, 1, 0), c(1, 0, 1), c(0, 1, 1), 
        c(1, 1, 1))
    A <- as.matrix(expand.grid(0:1, 0:1, 0:1))
    al <- A[sample(8, 1000, TRUE), ]
    eta <- (al %*% t(q)) == rep(rowSums(q), each = 1000)
    x <- (matrix(runif(13000), 1000) < ifelse(eta, 0.85, 0.15)) * 1
    colnames(x) <- paste0("i", 1:13)
    colnames(q) <- paste0("s", 1:3)
    o <- f(x, q)
    E <- t((A %*% t(q)) == rep(rowSums(q), each = 8))
    g <- s <- rep(0.2, 13)
    p <- rep(1/8, 8)
    for (it in 1:2000) {
        P <- ifelse(E, 1 - s, g)
        L <- exp(x %*% log(P) + (1 - x) %*% log(1 - P))
        W <- t(t(L) * p)
        W <- W/rowSums(W)
        p2 <- colMeans(W)
        r <- t(x) %*% W
        n <- matrix(colSums(W), 13, 8, byrow = TRUE)
        g2 <- rowSums(r * !E)/rowSums(n * !E)
        s2 <- 1 - rowSums(r * E)/rowSums(n * E)
        d <- max(abs(c(g2 - g, s2 - s, p2 - p)))
        g <- g2
        s <- s2
        p <- p2
        if (d < 1e-10) 
            break
    }
    same("guessing (own EM algorithm)", o$item_parameters$guess, g, 0.003)
    same("slipping", o$item_parameters$slip, s, 0.003)
    M <- W %*% A
    k <- o$mastery
    # The package stops estimating sooner. With CDM's conv.crit = 1e-8 the largest
    # difference falls from 0.013 to 0.0000002.
    same("mastery probabilities", k$mastery_probability, M[cbind(as.integer(factor(k$person, 
        unique(k$person))), match(k$skill, colnames(q)))], 0.02)
    cat("  classified as in truth:", mean((M > 0.5) == al), "\n")
})

# 15. Residual correlations (Yen's Q3) after a Rasch model
recalculate(15, {
    f <- use(15)("check_q3")
    x <- twopl(800, rep(1, 8), seq(-1.5, 1.5, length.out = 8), 15)$x
    x[, 8] <- ifelse(runif(800) < 0.6, x[, 7], x[, 8])
    o <- f(as.data.frame(x), 0.2)
    b <- -eRm::RM(x)$betapar
    # Warm's weighted likelihood estimate for each sum score.
    ability <- sapply(0:8, function(r) uniroot(function(t) {
        p <- plogis(t - b)
        w <- p * (1 - p)
        r - sum(p) + sum(w * (1 - 2 * p))/(2 * sum(w))
    }, c(-8, 8), tol = 1e-09)$root)
    p <- plogis(outer(ability[rowSums(x) + 1], b, "-"))
    pairs <- lower.tri(o$q3)
    same("Q3 from plain residuals, as Yen defined it", o$q3[pairs], cor(x - p)[pairs], 0.002)
    same("Q3 from standardized residuals", o$q3[pairs], cor((x - p)/sqrt(p * (1 - p)))[pairs], 0.002)
})

# 17. Simulate a computerized adaptive test and summarise its accuracy
recalculate(17, {
    # The example on its own help page stops.
    bank <- data.frame(a = c(1, 1.2, 0.8), b = c(-1, 0, 1), c = c(0, 0, 0), d = c(1, 1, 1))
    print(use(17)("simulate_cat_accuracy")(bank, c(-0.5, 0, 0.5), 2)$summary)
})
