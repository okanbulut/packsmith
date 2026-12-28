# A test case with a known answer, made for packsmith. Classical item
# analysis: Missing answers, and an item that everyone gets right.
# Difficulty is the proportion among those who answered: 3 of 5 for i2
# and 2 of 5 for i4. The correlation of i1 does not exist, because
# everyone has the same score. It is missing, not 0, and not an error.
test_that("known answer: Missing answers, and an item that everyone gets right", {
  given <- local({
    x <- cbind(i1 = c(1, 1, 1, 1, 1, 1), i2 = c(1, 1, 1, 0, 0, NA), i3 = c(1, 1, 0, 1, 
        0, 0), i4 = c(1, NA, 0, 0, 0, 1))
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- item_analysis(x, group_share = 0.30)
    list(difficulty = result$difficulty, corrected_r_of_i1 = result$item_rest_correlation[1L])
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(difficulty = "proportion right for each item, among those who answered it", corrected_r_of_i1 = "correlation of i1 with the total of the other items")
  answer <- list(difficulty = c(1, 0.6, 0.5, 0.4), corrected_r_of_i1 = NA_real_)
  within <- list(difficulty = 0.001, corrected_r_of_i1 = 0.001)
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
