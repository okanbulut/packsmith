test_that("fit_grm marginalizes missing responses and removes all-missing people", {
  set.seed(2102)
  n <- 3000L
  a <- c(1.1, 1.5, 0.9, 1.7)
  b <- c(-0.7, 0.4, -0.2, 0.8)
  theta <- stats::rnorm(n)
  p <- sapply(seq_along(a), function(j) stats::plogis(a[j] * (theta - b[j])))
  x <- 1L + (matrix(stats::runif(n * 4L), ncol = 4L) < p)
  x[matrix(stats::runif(n * 4L), ncol = 4L) < 0.18] <- NA
  x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]
  colnames(x) <- paste0("q", 1:4)
  x_all <- rbind(x, matrix(NA_real_, nrow = 3, ncol = 4))
  fit <- fit_grm(x_all)
  without_empty <- fit_grm(x)
  item_names <- colnames(x)
  get_a <- function(z) z$items$discrimination[match(item_names, z$items$item)]
  get_b <- function(z) z$thresholds$threshold[match(item_names, z$thresholds$item)]
  expect_equal(get_a(fit), get_a(without_empty), tolerance = 1e-6)
  expect_equal(get_b(fit), get_b(without_empty), tolerance = 1e-6)
  for (j in 1:4) {
    for (k in 1:2) {
      hit <- fit$categories$item == item_names[j] & fit$categories$category == k
      expect_equal(sum(hit), 1L)
      expect_equal(fit$categories$count[hit], sum(x[, j] == k, na.rm = TRUE))
    }
  }

  # Independently maximize the marginal likelihood: an NA contributes a factor
  # of one for that item, and normal-trait integration uses a fine fixed grid.
  keys <- apply(ifelse(is.na(x), "M", as.character(x)), 1, paste, collapse = ":")
  first <- !duplicated(keys)
  patterns <- x[first, , drop = FALSE]
  counts <- tabulate(match(keys, keys[first]), nbins = sum(first))
  grid <- seq(-6, 6, by = 0.15)
  weights <- stats::dnorm(grid)
  weights <- weights / sum(weights)
  objective <- function(par) {
    aa <- exp(par[1:4])
    bb <- par[5:8]
    log_prob <- matrix(0, nrow(patterns), length(grid))
    for (j in 1:4) {
      pj <- stats::plogis(aa[j] * (grid - bb[j]))
      is_one <- as.numeric(!is.na(patterns[, j]) & patterns[, j] == 1)
      is_two <- as.numeric(!is.na(patterns[, j]) & patterns[, j] == 2)
      log_prob <- log_prob + outer(is_one, log1p(-pj)) + outer(is_two, log(pj))
    }
    -sum(counts * log(as.vector(exp(log_prob) %*% weights)))
  }
  ref <- stats::optim(rep(0, 8), objective, method = "BFGS",
                      control = list(maxit = 1000, reltol = 1e-10))
  expect_equal(ref$convergence, 0L)
  expect_lt(max(abs(get_a(fit) - exp(ref$par[1:4]))), 0.06)
  expect_lt(max(abs(get_b(fit) - ref$par[5:8])), 0.06)
})
