test_that("graded response estimates agree with ltm", {
  set.seed(1041)
  n <- 500
  theta <- rnorm(n)
  slopes <- c(0.9, 1.2, 1.5, 1.1)
  thresholds <- c(-1, 0, 1)
  responses <- sapply(slopes, function(a) {
    u <- runif(n)
    rowSums(sapply(thresholds, function(b) u < plogis(a * (theta - b))))
  })
  colnames(responses) <- paste0("item", seq_len(ncol(responses)))

  set.seed(1042)
  actual <- fit_explanatory_irt(responses)
  reference <- ltm::grm(responses, IRT.param = TRUE,
                        control = list(GHk = 41, iter.qN = 500))
  ref_coef <- stats::coef(reference)

  # Locate item components without assuming their enclosing list name.
  find_item <- function(x, item) {
    if (!is.list(x) || is.data.frame(x)) return(NULL)
    if (!is.null(names(x)) && item %in% names(x)) return(x[[item]])
    for (part in x) {
      found <- find_item(part, item)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  item_parameters <- function(x) {
    if (is.matrix(x) || is.data.frame(x)) {
      p <- as.numeric(x[1, ])
      names(p) <- colnames(x)
    } else {
      p <- unlist(x)
    }
    a_name <- intersect(c("a1", "a", "Dscrmn"), names(p))[1]
    a <- unname(p[a_name])
    d_names <- paste0("d", seq_along(thresholds))
    b_names <- paste0("b", seq_along(thresholds))
    if (all(d_names %in% names(p))) {
      b <- -unname(p[d_names]) / a
    } else {
      b <- unname(p[b_names])
    }
    c(a, b)
  }
  estimated <- t(vapply(colnames(responses), function(item) {
    item_parameters(find_item(actual$coefficients, item))
  }, numeric(4)))
  expected <- cbind(ref_coef[, ncol(ref_coef)], ref_coef[, seq_len(3), drop = FALSE])
  # A global latent-axis reversal changes both slopes and thresholds.
  direction <- if (sum(estimated[, 1] * expected[, 1]) < 0) -1 else 1
  expect_equal(unname(estimated * direction), unname(expected), tolerance = 0.002)
  expect_equal(unname(actual$fit$log_likelihood),
               unname(as.numeric(stats::logLik(reference))), tolerance = 0.002)
})
