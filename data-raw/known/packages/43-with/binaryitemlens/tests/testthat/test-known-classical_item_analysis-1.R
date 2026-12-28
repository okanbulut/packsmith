# A test case with a known answer, made for packsmith. Classical item
# analysis: Twenty people, five items, by hand.
# For i3, the ten people who were right have a mean of 2.6 on the other
# items, the others 1.4. The standard deviation of these scores is
# 1.1832 (divided by n). (2.6 - 1.4) * sqrt(0.5 * 0.5) / 1.1832 =
# 0.5071. 30% of twenty people is six in each group: totals 5, 5, 4, 4,
# 4, 4 against 1, 1, 1, 1, 0, 0. For i1 that is 6/6 - 2/6 = 0.667.
test_that("known answer: Twenty people, five items, by hand", {
  given <- local({
    x <- rbind(c(1, 1, 1, 1, 1), c(1, 1, 1, 1, 0), c(1, 1, 1, 0, 1), c(1, 1, 1, 0, 0), 
        c(1, 1, 0, 1, 0), c(1, 1, 0, 0, 0), c(1, 0, 1, 0, 0), c(1, 0, 0, 0, 0), c(0, 
            1, 0, 0, 0), c(0, 0, 0, 0, 0))
    x <- x[rep(1:10, each = 2), ]
    colnames(x) <- paste0("i", 1:5)
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- item_analysis(x, group_share = 0.30)
    list(difficulty = result$difficulty, corrected_r = result$item_rest_correlation, upper_minus_lower = result$high_minus_low)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(difficulty = "proportion right for each item", corrected_r = "correlation of each item with the total of the other items", upper_minus_lower = "for each item, proportion right in the group with the highest totals minus that in the group with the lowest, with 30% of the people in each group")
  answer <- list(difficulty = c(0.8, 0.7, 0.5, 0.3, 0.2), corrected_r = c(0.4729, 0.4193, 0.5071, 0.4193, 0.4729), upper_minus_lower = c(0.666666666666667, 0.666666666666667, 1, 0.666666666666667, 0.666666666666667))
  within <- list(difficulty = 0.001, corrected_r = 0.001, upper_minus_lower = 0.001)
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
