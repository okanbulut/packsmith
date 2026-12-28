# A test case with a known answer, made for packsmith. Mantel-Haenszel
# DIF: Groups of different ability, one item with DIF.
# No calculation by hand: R itself and difR agree. The true odds ratios
# are exp(0.8) = 2.23 for i1 and 1 for i10, within sampling error.
test_that("known answer: Groups of different ability, one item with DIF", {
  given <- local({
    set.seed(5)
    n <- 1500
    group <- rep(c("reference", "focal"), each = n)
    theta <- rnorm(2 * n) - 0.7 * (group == "focal")
    difficulty <- c(0, seq(-1.5, 1.5, length.out = 19))
    shift <- 0.8 * (group == "focal")
    x <- sapply(1:20, function(j) {
        (runif(2 * n) < plogis(theta - difficulty[j] - shift * (j == 1))) * 1
    })
    colnames(x) <- paste0("i", 1:20)
    list(x = x, group = group)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- check_mh_dif(responses = x, group = group, focal = "focal")
    items <- result$results[match(c("i1", "i10"), result$results$item), ]
    list(odds_ratio = items$odds_ratio)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(odds_ratio = "Mantel-Haenszel common odds ratio of items i1 and i10, above 1 if the item is easier for the reference group")
  answer <- list(odds_ratio = c(2.562, 1.023))
  within <- list(odds_ratio = 0.01)
  for (what in names(answer)) {
    got <- as.numeric(unlist(value[[what]]))
    if (length(got) != length(answer[[what]])) {
      stop(sprintf("There should be %s for %s (%s), but there are %s.",
                   length(answer[[what]]), what, about[[what]], length(got)))
    }
    off <- is.na(got) != is.na(answer[[what]]) | abs(got - answer[[what]]) > within[[what]]
    show <- function(x) paste(format(round(x, 4), trim = TRUE, drop0trailing = TRUE), collapse = ", ")
    expect(!any(off, na.rm = TRUE), sprintf(
      "The %s should be %s (within %s), but is %s.",
      about[[what]], show(answer[[what]]), within[[what]], show(got)
    ))
  }
})
