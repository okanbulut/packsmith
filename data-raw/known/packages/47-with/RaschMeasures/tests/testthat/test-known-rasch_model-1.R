# A test case with a known answer, made for packsmith. Rasch model:
# Three items that fit the model perfectly.
# Among people with one right answer, the chance that it is item i is
# exp(-b_i) divided by the sum over the items. Counts of 80, 40 and 20
# therefore mean steps of log(2) = 0.6931. The groups with 0 and 3 and
# with 1 and 2 right answers are equally large, so a normal
# distribution of ability fits perfectly too.
test_that("known answer: Three items that fit the model perfectly", {
  given <- local({
    patterns <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0), c(0, 0, 1), c(1, 1, 0), c(1, 
        0, 1), c(0, 1, 1), c(1, 1, 1))
    x <- patterns[rep(1:8, c(120, 80, 40, 20, 80, 40, 20, 120)), ]
    colnames(x) <- paste0("i", 1:3)
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- fit_rasch(x)
    difficulty <- result$items$difficulty
    list(difficulty = difficulty - mean(difficulty))
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(difficulty = "difficulty of each item, after subtracting their mean")
  answer <- list(difficulty = c(-0.693147180559945, 0, 0.693147180559945))
  within <- list(difficulty = 0.01)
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
