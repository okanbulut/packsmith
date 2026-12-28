# Recalculates what the packages in packages/ return, without packsmith: in base R,
# on data simulated here. Only 33 also uses e1071, for the same kind of classifier, and
# the repeats of 31 and 40 use lavaan and lme4, for the same estimation.
# Usage: Rscript data-raw/ten/recalculate.R [requests, such as 32 or "38 again"]
# Requests 38 and 39 stopped at first, so they have a package only from the repeat.
wanted <- commandArgs(TRUE)

use <- function(id, folder = "packages") {
  path <- list.files(file.path("data-raw/ten", folder), sprintf("^%02d-", id), full.names = TRUE)
  suppressMessages(suppressWarnings(
    pkgload::load_all(path, quiet = TRUE, attach = FALSE, export_all = FALSE)
  ))
  function(f) getExportedValue(read.dcf(file.path(path, "DESCRIPTION"))[1, "Package"], f)
}

same <- function(what, theirs, mine, tolerance = 1e-8) {
  theirs <- as.numeric(unlist(theirs))
  mine <- as.numeric(unlist(mine))
  gap <- if (length(theirs) == length(mine)) max(abs(theirs - mine), na.rm = TRUE) else NA
  ok <- !is.na(gap) && gap <= tolerance && identical(is.na(theirs), is.na(mine))
  cat(sprintf("  %-52s %s (largest difference %.2g)\n", what, if (ok) "agrees" else "DIFFERS", gap))
}

recalculate <- function(id, code) {
  if (length(wanted) && !id %in% wanted) return(invisible())
  cat("#", id, "\n")
  tryCatch(eval(substitute(code), new.env(parent = globalenv())), error = function(e) {
    cat("  ERROR", conditionMessage(e), "\n")
  })
  invisible()
}

quiet <- function(code) {
  utils::capture.output(out <- suppressMessages(suppressWarnings(code)))
  out
}

# Unidimensionality: the known number of factors, and the CSN statistic by hand.
recalculate(31, {
  package <- use(31)
  factors <- function(loadings, seed) {
    set.seed(seed)
    theta <- matrix(rnorm(800 * ncol(loadings)), 800)
    noise <- sapply(sqrt(1 - rowSums(loadings^2)), function(s) rnorm(800, 0, s))
    x <- (theta %*% t(loadings) + noise > 0) * 1
    colnames(x) <- paste0("i", 1:8)
    quiet(package("parallel_unidim")(x, iterations = 20))$n_factors
  }
  one <- matrix(0.7, 8, 1)
  two <- cbind(rep(c(0.75, 0), each = 4), rep(c(0, 0.75), each = 4))
  same("two factors", sapply(1:3, factors, loadings = two), rep(2, 3))
  same("one factor", sapply(1:3, factors, loadings = one), rep(1, 3))

  csn <- function(x) {
    total <- rowSums(x)
    sum(sapply(1:7, function(k) {
      y <- x[total == k, , drop = FALSE]
      if (nrow(y) < 2) return(0)
      covariance <- cov(y) * (nrow(y) - 1) / nrow(y)
      nrow(y) / nrow(x) * max(covariance[upper.tri(covariance)])
    }))
  }
  answers <- function(group, seed) {
    set.seed(seed)
    theta <- matrix(rnorm(1200), 600)
    p <- plogis(1.7 * sweep(theta[, group], 2, seq(-0.8, 0.8, length.out = 8)))
    x <- (matrix(runif(4800), 600) < p) * 1
    colnames(x) <- paste0("i", 1:8)
    x
  }
  for (group in list(rep(1, 8), rep(1:2, each = 4))) {
    data <- lapply(1:8, answers, group = group)
    out <- lapply(data, function(x) quiet(package("csn_unidim")(x, replications = 40)))
    same("CSN statistic", sapply(out, `[[`, "statistic"), sapply(data, csn))
    cat("  rejected:", sum(sapply(out, `[[`, "p_value") < 0.05), "of 8, with",
        max(group), "trait(s)\n")
  }
})

# Simulated responses: category proportions against the formulas.
recalculate(32, {
  f <- use(32)("simulate_responses")
  set.seed(32)
  n <- 40000
  D <- 1.7
  a <- 1.3
  d <- c(-1, 0.2, 1.1)
  items <- data.frame(a = c(a, a))
  items$d <- list(d, d)
  for (theta in c(-1.5, 0, 1.2)) {
    share <- function(model) {
      x <- f(rep(theta, n), model, items, D = D)[, 1]
      tabulate(x + 1, 4) / n
    }
    above <- c(1, plogis(D * a * (theta - d)), 0)
    steps <- exp(c(0, cumsum(D * a * (theta - d))))
    same(paste("graded response, theta", theta), share("GRM"), -diff(above), 0.01)
    same(paste("partial credit, theta", theta), share("GPCM"), steps / sum(steps), 0.01)
    x <- f(rep(theta, n), "3PL", data.frame(a = c(0.8, 1.4), b = c(-0.5, 0.9), g = c(0.2, 0.15)), D = D)
    p <- c(0.2, 0.15) + c(0.8, 0.85) * plogis(D * c(0.8, 1.4) * (theta - c(-0.5, 0.9)))
    same(paste("3PL, theta", theta), colMeans(x), p, 0.01)
  }
})

# Short answers: an own table of words with the same classifier, and agreement by hand.
recalculate(33, {
  package <- use(33)
  set.seed(33)
  words <- list(c("plants", "grow"), c("plants", "need", "sunlight"),
                c("sunlight", "photosynthesis", "glucose", "energy"))
  noise <- c("the", "a", "because", "really", "think", "it", "water", "leaf", "plants", "sunlight")
  answer <- function(score) {
    paste(sample(c(sample(words[[score + 1]], 1), sample(noise, 5))), collapse = " ")
  }
  score <- sample(0:2, 300, TRUE)
  text <- sapply(score, answer)
  new_text <- sapply(sample(0:2, 200, TRUE), answer)
  vocabulary <- sort(unique(unlist(strsplit(text, " "))))
  counts <- function(text) {
    t(sapply(strsplit(text, " "), function(w) as.numeric(table(factor(w, vocabulary)))))
  }
  own <- e1071::svm(counts(text), factor(score), kernel = "linear", scale = FALSE, cost = 1)
  scorer <- package("train_scorer")(text, score)
  same("scores of new answers", package("score_responses")(scorer, new_text)$predicted_score,
       as.character(predict(own, counts(new_text))))

  human <- sample(0:3, 150, TRUE)
  machine <- pmin(3, pmax(0, human + sample(-2:2, 150, TRUE, c(0.05, 0.15, 0.6, 0.15, 0.05))))
  m <- quiet(package("scoring_accuracy")(machine, human))$metrics
  observed <- table(factor(machine, 0:3), factor(human, 0:3)) / 150
  weight <- outer(0:3, 0:3, "-")^2
  kappa <- 1 - sum(weight * observed) / sum(weight * outer(rowSums(observed), colSums(observed)))
  same("quadratic weighted kappa", m$quadratic_weighted_kappa, kappa)
  same("agreement and errors",
       m[c("exact_agreement", "adjacent_agreement", "mean_absolute_error", "root_mean_squared_error")],
       c(mean(machine == human), mean(abs(machine - human) <= 1), mean(abs(machine - human)),
         sqrt(mean((machine - human)^2))))
})

# Adaptive test: an own one with maximum information and EAP, item by item.
recalculate(34, {
  f <- use(34)("simulate_cat")
  set.seed(34)
  size <- 50
  bank <- cbind(a = runif(size, 0.7, 2), b = rnorm(size), c = runif(size, 0, 0.2), d = 1)
  theta <- c(-1.5, -0.6, 0, 0.4, 1.3, 2)
  p <- function(t, j) bank[j, 3] + (1 - bank[j, 3]) * plogis(bank[j, 1] * (t - bank[j, 2]))
  information <- function(t, j) {
    bank[j, 1]^2 * (1 - p(t, j)) / p(t, j) * ((p(t, j) - bank[j, 3]) / (1 - bank[j, 3]))^2
  }
  x <- t(sapply(theta, function(t) (runif(size) < p(t, 1:size)) * 1))
  grid <- seq(-4, 4, length.out = 33)
  eap <- function(j, x) {
    weight <- dnorm(grid) * sapply(grid, function(t) prod(ifelse(x == 1, p(t, j), 1 - p(t, j))))
    mean <- sum(grid * weight) / sum(weight)
    c(mean, sqrt(sum((grid - mean)^2 * weight) / sum(weight)))
  }
  adaptive <- function(x, longest, precision) {
    now <- c(0, Inf)
    used <- integer()
    while (length(used) < longest && now[2] > precision) {
      left <- setdiff(1:size, used)
      used <- c(used, left[which.max(information(now[1], left))])
      now <- eap(used, x[used])
    }
    list(items = used, estimate = now[1], error = now[2])
  }
  for (rule in list(list(rule = "length", thr = 10), list(rule = "precision", thr = 0.45))) {
    fixed <- rule$rule == "length"
    own <- lapply(1:6, function(i) {
      adaptive(x[i, ], if (fixed) rule$thr else size, if (fixed) 0 else rule$thr)
    })
    o <- quiet(f(bank, theta, x, start = list(theta = 0, startSelect = "MFI"),
                 test = list(method = "EAP", itemSelect = "MFI"), stop = rule,
                 final = list(method = "EAP")))
    same(paste("items, stopping by", rule$rule), o$administrations$item_id, lapply(own, `[[`, "items"))
    same("ability estimates", o$examinees$estimated_ability, lapply(own, `[[`, "estimate"), 0.001)
    same("standard errors", o$examinees$standard_error, lapply(own, `[[`, "error"), 0.001)
  }
})

# Process data: patterns and transitions counted one by one.
recalculate(35, {
  package <- use(35)
  set.seed(35)
  actions <- sort(c("start", "read", "calc", "note", "submit"))
  logs <- lapply(1:60, function(i) {
    x <- sample(actions, sample(0:15, 1), TRUE)
    x[runif(length(x)) < 0.08] <- NA
    x
  })
  moves <- matrix(0, 5, 5, dimnames = list(actions, actions))
  seen <- list()
  for (i in seq_along(logs)) {
    x <- logs[[i]]
    for (k in seq_along(x)) for (n in 1:3) {
      part <- x[k + seq_len(n) - 1]
      if (anyNA(part)) next
      name <- paste(part, collapse = ">")
      seen[[name]] <- c(seen[[name]], i)
      if (n == 2) moves[part[1], part[2]] <- moves[part[1], part[2]] + 1
    }
  }
  model <- quiet(package("transition_model")(logs))
  same("transition counts", model$count, moves)
  same("transition probabilities", model$probability, moves / rowSums(moves))
  found <- package("common_patterns")(logs, 1:3)
  name <- sapply(found$pattern, paste, collapse = ">")
  same("number of patterns", nrow(found), length(seen))
  same("occurrences", found$occurrences, lengths(seen[name]))
  same("respondents", found$respondents, sapply(seen[name], function(i) length(unique(i))))
})

# Path model with two mediators in a row, two moderators and a covariate.
recalculate(36, {
  f <- use(36)("path_effects")
  set.seed(36)
  n <- 300
  d <- data.frame(x = rnorm(n), w = rnorm(n, 1), g = sample(c("a", "b"), n, TRUE), age = rnorm(n))
  d$m1 <- 0.5 * d$x + 0.3 * d$x * d$w + 0.2 * d$w + 0.1 * d$age + rnorm(n)
  d$m2 <- 0.4 * d$m1 + 0.2 * d$x + rnorm(n)
  d$y <- 0.3 * d$m1 + 0.4 * d$m2 + 0.2 * d$m2 * (d$g == "b") + 0.1 * d$x + rnorm(n)
  own <- function(d) {
    a <- coef(lm(m1 ~ x * w + age, d))
    b <- coef(lm(m2 ~ x + m1 + age, d))
    y <- coef(lm(y ~ x + m1 + m2 * g + age, d))
    out <- c(a["x"], a["x:w"], b["x"], b["m1"], y["x"], y["m1"], y["m2"], y["m2:gb"])
    for (g in 0:1) for (w in 0:2) {
      first <- a[["x"]] + w * a[["x:w"]]
      last <- y[["m2"]] + g * y[["m2:gb"]]
      out <- c(out, first * y[["m1"]], b[["x"]] * last, first * b[["m1"]] * last)
    }
    unname(out)
  }
  o <- f(d, "x", "y", c("m1", "m2"), moderators = list("x -> m1" = "w", "m2 -> y" = "g"),
         covariates = "age", moderator_values = list(w = 0:2), bootstrap = 400)$effects
  row <- c(sapply(c("x -> m1", "x -> m1 : w", "x -> m2", "m1 -> m2", "x -> y", "m1 -> y",
                    "m2 -> y", "m2 -> y : g=b"), function(path) {
    which(o$path == path & o$effect %in% c("path", "interaction"))
  }), which(o$effect == "conditional_indirect"))
  same("effects (8 paths, 18 conditional indirect)", o$estimate[row], own(d))
  limits <- apply(replicate(600, own(d[sample(n, replace = TRUE), ])), 1, quantile, c(0.025, 0.975))
  same("bootstrap intervals (random)", rbind(o$conf_low[row], o$conf_high[row]), limits, 0.05)
})

# Data cleaning: every cell by hand.
recalculate(37, {
  package <- use(37)
  set.seed(37)
  items <- paste0("q", 1:8)
  chance <- c(rep(0.17, 5), 0.05, 0.05, 0.05)
  x <- matrix(sample(c(1:5, 9, 7, NA), 1600, TRUE, chance), 200, dimnames = list(NULL, items))
  x[1, ] <- NA
  x[2, ] <- c(3, rep(NA, 7))
  cleaned <- package("clean_responses")(
    as.data.frame(x), setNames(rep(list(1:5), 8), items), setNames(rep(list(9), 8), items), TRUE
  )
  own <- x
  own[x %in% c(7, 9)] <- NA
  same("cleaned responses", as.matrix(cleaned$data), own)
  same("entries in the log", nrow(cleaned$audit), sum(x %in% c(7, 9)))
  bounds <- function(value) c(q2 = value, q5 = value)
  same("reversed", package("reverse_items")(cleaned$data, c("q2", "q5"), bounds(1), bounds(5))[c("q2", "q5")],
       6 - own[, c("q2", "q5")])
  missing <- package("summarize_missing")(cleaned$data, items)
  same("missing by item", missing$items$pct_missing, 100 * colMeans(is.na(own)))
  same("missing by person", missing$respondents$pct_missing, 100 * rowMeans(is.na(own)))
  longest <- apply(own, 1, function(v) {
    run <- best <- 0
    for (i in seq_along(v)) {
      run <- if (is.na(v[i])) 0 else if (i > 1 && v[i] %in% v[i - 1]) run + 1 else 1
      best <- max(best, run)
    }
    if (best == 0) NA else best
  })
  patterns <- package("screen_response_patterns")(cleaned$data, items)
  same("longest run", patterns$longest_run, longest)
  same("variability", patterns$irv, apply(own, 1, sd, na.rm = TRUE))
})

# Explanatory model: own marginal maximum likelihood for a graded response model with
# a person characteristic. Then an item characteristic with a known effect of 0.7.
recalculate(40, {
  f <- use(40)("fit_explanatory_irt")
  set.seed(40)
  n <- 700
  group <- rbinom(n, 1, 0.5)
  theta <- 0.8 * group + rnorm(n)
  slope <- c(1, 1.3, 0.8, 1.6, 1.2)
  high <- c(1.5, 0.8, 1, 1.4, 0.3)
  low <- high - c(1.5, 1.8, 1.2, 2, 1.4)
  x <- sapply(1:5, function(j) {
    u <- runif(n)
    (u < plogis(slope[j] * theta + high[j])) + (u < plogis(slope[j] * theta + low[j]))
  })
  colnames(x) <- paste0("i", 1:5)
  node <- seq(-5, 5, length.out = 41)
  weight <- dnorm(node) / sum(dnorm(node))
  minus_loglik <- function(p) {
    total <- 0
    for (g in 0:1) {
      value <- matrix(0, sum(group == g), 41)
      for (j in 1:5) {
        at <- p[j] * (node + p[16] * g) + p[5 + j]
        one <- plogis(at)
        two <- plogis(at - exp(p[10 + j]))
        value <- value + log(rbind(1 - one, one - two, two))[x[group == g, j] + 1, ]
      }
      total <- total + sum(log(exp(value) %*% weight))
    }
    -total
  }
  own <- optim(c(rep(1, 10), rep(0.4, 5), 0), minus_loglik, method = "BFGS",
               control = list(maxit = 300, reltol = 1e-11))
  p <- own$par
  o <- quiet(f(x, person_covariates = data.frame(group), latent_regression = ~group))
  same("item parameters (random search)", t(sapply(o$coefficients[1:5], function(m) m[1, c("a1", "d1", "d2")])),
       cbind(p[1:5], p[6:10], p[6:10] - exp(p[11:15])), 0.1)
  same("effect of the person characteristic", o$coefficients$lr.betas["par", "F1_group"], p[16], 0.05)
  same("log-likelihood", o$fit$log_likelihood, -own$value, 3)

  wording <- c(0, 0, 1, 1, 0, 1)
  easy <- c(-0.4, 0.3, 0, 0.2, -0.1, 0) + 0.7 * wording
  theta <- rnorm(500)
  y <- sapply(1:6, function(j) {
    u <- runif(500)
    (u < plogis(theta + easy[j] + 0.8)) + (u < plogis(theta + easy[j] - 0.8))
  })
  colnames(y) <- paste0("i", 1:6)
  o <- quiet(f(y, item_covariates = data.frame(wording), fixed = ~ 1 + wording))
  same("effect of the item characteristic", o$coefficients[[1]]["par", "wording"], 0.7, 0.35)
})

# ---- The repeats, after packsmith was improved ----------------------------------

again <- function(id) use(id, "packages-after-fixes")

# Unidimensionality once more. Horn's rule on principal components is the comparison.
recalculate("31 again", {
  package <- again(31)
  one <- matrix(seq(0.5, 0.8, length.out = 8), 8, 1)
  two <- cbind(rep(c(0.75, 0), each = 4), rep(c(0, 0.75), each = 4))
  answers <- function(loadings, cuts, seed) {
    set.seed(seed)
    theta <- matrix(rnorm(800 * ncol(loadings)), 800)
    noise <- sapply(sqrt(1 - rowSums(loadings^2)), function(s) rnorm(800, 0, s))
    x <- matrix(findInterval(theta %*% t(loadings) + noise, cuts), 800)
    colnames(x) <- paste0("i", 1:8)
    x
  }
  horn <- function(x) {
    values <- function(x) eigen(cor(x), only.values = TRUE)$values
    chance <- apply(replicate(50, values(apply(x, 2, sample))), 1, quantile, 0.95)
    which(values(x) <= chance)[1] - 1
  }
  number <- function(data) {
    sapply(data, function(x) quiet(package("parallel_dimensions")(x, iterations = 20))$n_factors)
  }
  for (kind in c("ordinal", "binary")) for (factors in 1:2) {
    cuts <- if (kind == "binary") 0 else c(-1, 0, 1)
    data <- lapply(1:4, answers, loadings = list(one, two)[[factors]], cuts = cuts)
    cat("  ", kind, ", true number ", factors, ": package ", toString(number(data)),
        "; Horn's rule ", toString(sapply(data, horn)), "\n", sep = "")
  }
  x <- answers(one, c(-1, 0, 1), 9)
  fit <- package("one_factor_fit")(x)
  own <- lavaan::cfa(paste("f =~", paste(colnames(x), collapse = " + ")), as.data.frame(x),
                     ordered = TRUE, std.lv = TRUE)
  same("fit of the one-factor model", fit$fit, lavaan::fitMeasures(own, c(
    "chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "rmsea.scaled", "srmr"
  )))
  same("loadings, against the true ones", fit$loadings$loading, one, 0.1)
})

# Generated items: every combination, put together with sub().
recalculate("38 again", {
  aspects <- c("trust in teachers", "sense of safety", "peer support")
  templates <- c("I often think about {aspect}.", "At school, {domain} depends on {aspect}.")
  o <- again(38)("generate_items")("school climate", aspects, templates)
  own <- unlist(lapply(aspects, function(a) {
    sub("{domain}", "school climate", sub("{aspect}", a, templates, fixed = TRUE), fixed = TRUE)
  }))
  cat("  ", length(own), " items: ", if (identical(o$question, own)) "agrees" else "DIFFERS", "\n", sep = "")
})

# Accuracy and response time: one cell at a time.
recalculate("39 again", {
  set.seed(39)
  right <- matrix(sample(c(0, 1, NA), 300, TRUE, c(0.4, 0.5, 0.1)), 50)
  time <- matrix(rlnorm(300, 3, 0.5), 50)
  time[sample(300, 15)] <- NA
  own <- right
  for (i in seq_along(own)) own[i] <- if (is.na(right[i]) || is.na(time[i])) NA else right[i] / time[i]
  same("scores", again(39)("score_responses")(right, time), own)
})

# Explanatory partial credit model: own table of steps for a logistic mixed model.
recalculate("40 again", {
  f <- again(40)("fit_poly_explanatory")
  for (seed in 1:3) {
    set.seed(400 + seed)
    d <- expand.grid(person = 1:400, item = 1:8)
    d$group <- rbinom(400, 1, 0.5)[d$person]
    d$wording <- rep(0:1, 4)[d$item]
    eta <- rnorm(400)[d$person] + 0.5 * d$group + 0.7 * d$wording
    p <- cbind(1, exp(eta + 0.6), exp(2 * eta + 0.1))
    p <- p / rowSums(p)
    u <- runif(nrow(d))
    d$score <- as.integer((u > p[, 1]) + (u > p[, 1] + p[, 2]))
    steps <- rbind(transform(d[d$score <= 1, ], step = "1", up = score),
                   transform(d[d$score >= 1, ], step = "2", up = score - 1))
    own <- lme4::glmer(up ~ 0 + step + wording + group + (1 | person), steps, binomial)
    o <- quiet(f(d, "person", "item", "score",
                 resp ~ 0 + step + wording + group + (1 | person_id)))$fixed_effects
    same("steps and effects", o$estimate, lme4::fixef(own), 1e-4)
    same("item and person effect, true values 0.7 and 0.5", o$estimate[3:4], c(0.7, 0.5), 0.2)
  }
})
