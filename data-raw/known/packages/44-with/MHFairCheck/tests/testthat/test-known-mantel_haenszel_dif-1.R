# A test case with a known answer, made for packsmith. Mantel-Haenszel
# DIF: Three items, by hand.
# Only scores 1 and 2 count. Score 1: reference 10 right and 20 wrong,
# focal 5 and 25. Score 2: 30 and 10 against 20 and 20. (10 * 25 / 60 +
# 30 * 20 / 80) / (20 * 5 / 60 + 10 * 20 / 80) = 11.667 / 4.167 = 2.8.
# Expected right answers of the reference group: 7.5 and 25, variances
# 2.8602 and 4.7468. (|40 - 32.5| - 0.5)^2 / 7.6070 = 6.4414. Without
# the correction of 0.5 it would be 7.3945.
test_that("known answer: Three items, by hand", {
  given <- local({
    patterns <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0), c(0, 0, 1), c(1, 1, 0), c(1, 
        0, 1), c(0, 1, 1), c(1, 1, 1))
    reference <- c(5, 10, 10, 10, 10, 15, 15, 25)
    focal <- c(15, 12, 13, 5, 20, 10, 10, 15)
    x <- rbind(patterns[rep(1:8, reference), ], patterns[rep(1:8, focal), ])
    colnames(x) <- c("a", "b", "studied")
    group <- rep(c("reference", "focal"), c(100, 100))
    list(x = x, group = group)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- check_mh_dif(responses = x, group = group, focal = "focal")
    item <- result$results[match("studied", result$results$item), ]
    list(odds_ratio = item$odds_ratio, delta = item$delta, chi_squared = item$chi_square)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(odds_ratio = "Mantel-Haenszel common odds ratio of the item named studied, above 1 if the item is easier for the reference group", delta = "ETS delta of that item, negative if it is harder for the focal group", chi_squared = "Mantel-Haenszel chi-squared of that item, with the continuity correction")
  answer <- list(odds_ratio = 2.8, delta = -2.41960563037572, chi_squared = 6.4414)
  within <- list(odds_ratio = 0.001, delta = 0.001, chi_squared = 0.001)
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
