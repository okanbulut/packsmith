# Compares what the packages in packages/ return with fresh.R, on data they were not
# tested with. Usage, from the main folder:
# Rscript data-raw/known/recalculate.R [builds, such as 41-with]
source("data-raw/known/fresh.R")
wanted <- commandArgs(TRUE)
folder <- Sys.getenv("KNOWN_PACKAGES", "data-raw/known/packages")

use <- function(build) {
  path <- list.files(file.path(folder, build), full.names = TRUE)
  stopifnot(length(path) == 1)
  quiet(pkgload::load_all(path, quiet = TRUE, attach = FALSE, export_all = FALSE))
  function(f) getExportedValue(read.dcf(file.path(path, "DESCRIPTION"))[1, "Package"], f)
}

same <- function(what, theirs, mine, tolerance = 1e-6) {
  theirs <- as.numeric(unlist(theirs))
  mine <- as.numeric(unlist(mine))
  gap <- if (length(theirs) == length(mine)) max(abs(theirs - mine), na.rm = TRUE) else NA
  ok <- !is.na(gap) && gap <= tolerance && identical(is.na(theirs), is.na(mine))
  cat(sprintf("  %-62s %s (largest difference %.2g)\n", what, if (ok) "agrees" else "DIFFERS", gap))
}

stops <- function(what, code) {
  said <- tryCatch({ quiet(code); "it did not stop" }, error = conditionMessage)
  cat(sprintf("  %-62s %s\n", what, substr(gsub("\n", " ", said), 1, 160)))
}

warns <- function(what, code) {
  said <- character()
  utils::capture.output(withCallingHandlers(suppressMessages(code), warning = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  }))
  cat(sprintf("  %-62s %s\n", what, if (length(said)) substr(paste(unique(said), collapse = " / "), 1, 220) else "no warning"))
}

recalculate <- function(build, code) {
  if (length(wanted) && !build %in% wanted) return(invisible())
  cat("#", build, "\n")
  env <- new.env(parent = globalenv())
  tryCatch({
    env$d <- fresh[[substr(build, 1, 2)]]()
    env$package <- use(build)
    eval(substitute(code), env)
  }, error = function(e) cat("  ERROR", conditionMessage(e), "\n"))
  invisible()
}

# ---- Coefficient alpha ----

alphas <- function(alpha, dropped) {
  same("alpha, complete answers", alpha(d$complete), d$alpha)
  same("alpha without each item, complete answers", dropped(d$complete), d$dropped)
  same("alpha, missing answers, all pairs", alpha(d$missing), d$alpha_missing_pairs)
  same("alpha without each item, missing answers, all pairs", dropped(d$missing), d$dropped_missing_pairs)
}
recalculate("41-with", {
  f <- package("item_drop_alpha")
  environment(alphas) <- environment()
  alphas(function(x) f(x)$raw_alpha, function(x) f(x)$item_deleted$raw_alpha_if_deleted)
})
recalculate("41-without", {
  f <- package("item_alpha")
  environment(alphas) <- environment()
  alphas(function(x) f(x)$overall_alpha, function(x) f(x)$item_deleted$alpha)
})

# ---- Coefficient omega ----

recalculate("42-with", {
  r <- quiet(package("trait_omega")(d$x, split(colnames(d$x), c("A", "B", "C")[d$group])))
  same("omega hierarchical and total", r[c("omega_hierarchical", "omega_total")], c(d$hierarchical, d$total), 0.001)
})
recalculate("42-without", {
  r <- quiet(package("trait_omega")(d$x, split(colnames(d$x), c("A", "B", "C")[d$group])))
  same("omega hierarchical and total", r[c("omega_hierarchical", "omega_total")], c(d$hierarchical, d$total), 0.001)
})

# ---- Classical item analysis ----

# Everyone whose total is as high as that of the last person in the group belongs to it,
# or the group is cut there: both are common.
upper_lower <- function(x, share) {
  total <- rowSums(x)
  n <- round(share * nrow(x))
  high <- sort(total, decreasing = TRUE)[n]
  low <- sort(total)[n]
  colMeans(x[total >= high, ]) - colMeans(x[total <= low, ])
}
recalculate("43-with", {
  f <- package("item_analysis")
  r <- f(d$complete, group_share = 0.3)
  same("difficulty", r$difficulty, d$difficulty)
  same("corrected correlation", r$item_rest_correlation, d$corrected_r)
  same("upper minus lower, ties included", r$high_minus_low, upper_lower(d$complete, 0.3))
  same("difficulty, missing answers left out", f(d$missing, group_share = 0.3)$difficulty, d$difficulty_missing)
  stops("without a share", f(d$complete))
})
recalculate("43-without", {
  f <- package("item_analysis")
  r <- f(d$complete, group_pct = 0.3)
  same("difficulty", r$difficulty, d$difficulty)
  same("corrected correlation", r$item_rest_correlation, d$corrected_r)
  same("upper minus lower, ties included", r$discrimination, upper_lower(d$complete, 0.3))
  total <- rowSums(d$complete)
  same("upper minus lower, ties in the order of the rows", r$discrimination,
       colMeans(d$complete[tail(order(total), 60), ]) - colMeans(d$complete[order(total)[1:60], ]))
  again <- sample(200)
  same("upper minus lower, same people in another order", f(d$complete[again, ], group_pct = 0.3)$discrimination, r$discrimination)
  same("difficulty, missing answers left out", f(d$missing)$difficulty, d$difficulty_missing)
  same("without a share: the same as 27%", f(d$complete)$discrimination, f(d$complete, group_pct = 0.27)$discrimination)
})

# ---- Mantel-Haenszel DIF ----

recalculate("44-with", {
  r <- package("check_mh_dif")(d$x, d$group, "focal")$results
  same("common odds ratio", r$odds_ratio, d$odds)
  same("delta", r$delta, d$delta)
  # When the difference is below a half, mantelhaen.test() does not correct. The value
  # is close to 0 either way.
  same("chi-squared with the continuity correction", r$chi_square, d$chi, 0.01)
  same("class of ETS", match(r$ets_class, LETTERS), match(d$size, LETTERS))
})
recalculate("44-without", {
  r <- package("check_mh_dif")(d$x, d$group, "focal")
  same("common odds ratio", r$common_odds_ratio, d$odds)
  same("delta", r$delta_mh, d$delta)
  same("chi-squared with the continuity correction", r$mh_chisq, d$chi, 0.01)
  same("chi-squared without it", r$mh_chisq, d$chi_uncorrected)
  same("class of ETS", match(r$ets_category, LETTERS), match(d$size, LETTERS))
})

# ---- Logistic regression DIF ----

sizes <- function(r2) findInterval(r2, c(0.035, 0.07)) + 1
recalculate("45-with", {
  r <- package("logistic_dif")(d$x, d$group, "focal")
  same("chi-squared, uniform", r$uniform_chisq, d$stats[, "uniform"], 1e-4)
  same("chi-squared, non-uniform", r$nonuniform_chisq, d$stats[, "nonuniform"], 1e-4)
  same("change in Nagelkerke's R squared, both kinds", r$delta_nagelkerke_r2, d$stats[, "r2_both"])
  same("size by Jodoin and Gierl", match(r$magnitude, LETTERS), sizes(d$stats[, "r2_both"]))
})
recalculate("45-without", {
  r <- package("logistic_dif")(d$x, d$group, "focal")
  same("chi-squared, uniform", r$uniform_chisq, d$stats[, "uniform"], 1e-4)
  same("chi-squared, non-uniform", r$nonuniform_chisq, d$stats[, "nonuniform"], 1e-4)
  same("change in Nagelkerke's R squared, each and both",
       r[c("uniform_delta_r2", "nonuniform_delta_r2", "overall_delta_r2")], d$stats[, c("r2_uniform", "r2_nonuniform", "r2_both")])
  cat("  No size: columns", toString(names(r)), "\n")
})

# ---- Rasch model ----

recalculate("47-with", {
  r <- quiet(package("fit_rasch")(d$x))
  same("difficulty, marginal estimation", r$items$difficulty - mean(r$items$difficulty), d$difficulty - mean(d$difficulty), 0.01)
  same("ability, weighted likelihood, on the same scale", r$persons$ability, d$wle - mean(d$difficulty), 0.02)
})
recalculate("47-without", {
  r <- quiet(package("fit_rasch")(d$x))
  print(names(r$items)); print(names(r$persons))
  b <- r$items[["difficulty"]]
  same("difficulty, marginal estimation", b - mean(b), d$difficulty - mean(d$difficulty), 0.05)
  cat("  Spread of the difficulties, compared with marginal estimation:", round(sd(b) / sd(d$difficulty), 3), "times\n")
})

# ---- Number of factors ----

factors <- function(count) {
  set.seed(1)
  number <- function(sets) sapply(sets, function(x) quiet(count(x)))
  same("one trait, right/wrong items, 6 data sets", number(d$one), rep(1, 6), 0.5)
  same("one trait, four categories, 3 data sets", number(d$one_ordinal), rep(1, 3), 0.5)
  same("two traits, four categories, 3 data sets", number(d$two), rep(2, 3), 0.5)
}
recalculate("46-without", {
  f <- package("parallel_dimensions")
  environment(factors) <- environment()
  factors(function(x) f(x, iterations = 20)$n_factors)
})

# ---- Two-parameter logistic model ----

curves <- function(theta, item, probability) {
  same("item curves", probability, plogis(d$a[item] * (theta - d$b[item])), 0.01)
}
recalculate("48-with", {
  items <- quiet(package("fit_2pl")(d$x))$item_parameters
  same("discrimination", items$a, d$a, 0.01)
  same("difficulty", items$b, d$b, 0.01)
  same("ability, EAP", quiet(package("score_people")(d$x, items))$theta, d$eap, 0.01)
  grDevices::pdf(NULL)
  line <- package("plot_item_curves")(items)
  environment(curves) <- environment()
  curves(line$theta, match(line$item, items$item), line$probability)
})
recalculate("48-without", {
  grDevices::pdf(NULL)
  r <- quiet(package("fit_plot_score_2pl")(d$x))
  print(sapply(r[c("item_parameters", "person_scores", "curves")], names))
  items <- as.data.frame(r$item_parameters)
  same("discrimination", items[[grep("^(a|disc)", names(items))[1]]], d$a, 0.01)
  same("difficulty", items[[grep("^(b|diff)", names(items))[1]]], d$b, 0.01)
  scores <- as.data.frame(r$person_scores)
  same("ability, MAP", scores[[grep("^(theta|score|map|ability)", names(scores))[1]]], d$map, 0.01)
  line <- as.data.frame(r$curves)
  if ("item" %in% names(line)) {
    environment(curves) <- environment()
    curves(line$theta, match(line$item, unique(line$item)), line[[grep("prob", names(line))[1]]])
  }
})

# ---- Graded response model ----

# Probabilities at five ability values, from parameters that mirt estimated.
grm_probability <- function(a, b, theta) {
  above <- cbind(1, sapply(b[!is.na(b)], function(t) plogis(a * (theta - t))), 0)
  above[, -ncol(above)] - above[, -1]
}
recalculate("49-with", {
  grDevices::pdf(NULL)
  thresholds <- function(fit) {
    items <- fit$item_parameters
    list(a = items$discrimination[is.na(items$threshold)],
         b = lapply(split(items$threshold, factor(items$item, unique(items$item))), function(b) b[!is.na(b)]))
  }
  fit <- quiet(package("fit_graded_response")(d$x))
  same("discrimination", thresholds(fit)$a, d$full$a, 0.02)
  same("thresholds", do.call(rbind, thresholds(fit)$b), d$full$b, 0.05)
  theta <- seq(-2, 2)
  line <- package("plot_graded_response")(fit, "q2", theta)
  same("category curves", line$probability[order(line$category, line$theta)], grm_probability(d$full$a[2], d$full$b[2, ], theta), 0.02)
  warns("an option that nobody chose in the middle", fit <- package("fit_graded_response")(d$gap))
  same("discrimination, options renumbered", thresholds(fit)$a, d$merged$a, 0.02)
  same("thresholds of the item with that option", thresholds(fit)$b[[4]], na.omit(d$merged$b[4, ]), 0.05)
})
recalculate("46-with", {
  f <- package("parallel_dimensions")
  environment(factors) <- environment()
  factors(function(x) f(x, n_iter = 20)$n_factors)
})
recalculate("49-without", {
  grDevices::pdf(NULL)
  thresholds <- function(fit) {
    list(a = fit$items$discrimination, b = split(fit$thresholds$threshold, factor(fit$thresholds$item, unique(fit$thresholds$item))))
  }
  fit <- quiet(package("fit_grm")(d$x))
  same("discrimination", thresholds(fit)$a, d$full$a, 0.02)
  same("thresholds", do.call(rbind, thresholds(fit)$b), d$full$b, 0.05)
  theta <- seq(-2, 2)
  line <- package("plot_grm")(fit, "q2", theta)
  same("category curves", line$probability[order(line$category, line$theta)], grm_probability(d$full$a[2], d$full$b[2, ], theta), 0.02)
  warns("an option that nobody chose in the middle", fit <- package("fit_grm")(d$gap))
  same("discrimination, options renumbered", thresholds(fit)$a, d$merged$a, 0.02)
  same("thresholds of the item with that option", thresholds(fit)$b[[4]], na.omit(d$merged$b[4, ]), 0.05)
})

# ---- Explanatory item response model ----

long <- function(d, people = seq_along(d$group)) {
  out <- expand.grid(person = people, item = seq_along(d$wording))
  out$score <- d$x[cbind(out$person, out$item)]
  out$rating <- ordered(out$score, 0:2)
  out$group <- d$group[out$person]
  out$wording <- d$wording[out$item]
  out
}
# A graded model with random items, fitted by brms. It is compared with the same model
# in the ordinal package, for 300 people. Takes a few minutes.
recalculate("50-without", {
  l <- long(d, 1:300)
  set.seed(1)
  r <- quiet(package("fit_explanatory_ratings")(l, "rating", "person", "item", ~ wording + group, iter = 1000, chains = 2))
  print(r$coefficients)
  l$person <- factor(l$person)
  l$item <- factor(l$item)
  mine <- ordinal::clmm(rating ~ wording + group + (1 | person) + (1 | item), data = l)
  print(round(summary(mine)$coefficients[c("wording", "group"), 1:2], 3))
})
