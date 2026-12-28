# A test case with a known answer, made for packsmith. Rasch model: A
# thousand people, ten items.
# No calculation by hand: the marginal estimates of mirt and TAM agree
# to 0.0001. Conditional estimates (eRm) differ by at most 0.005, so
# they pass too. All are within 0.18 of the true difficulties, as
# expected with a thousand people.
test_that("known answer: A thousand people, ten items", {
  given <- local({
    set.seed(10)
    difficulty <- c(-1.5, -1.2, -0.8, -0.4, -0.1, 0.1, 0.4, 0.8, 1.2, 1.5)
    theta <- rnorm(1000, 0.3, 1.1)
    x <- sapply(difficulty, function(b) (runif(1000) < plogis(theta - b)) * 1)
    colnames(x) <- paste0("i", 1:10)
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
  answer <- list(difficulty = c(-1.325, -1.173, -0.904, -0.314, -0.071, 0.11, 0.42, 0.692, 1.163, 1.402))
  within <- list(difficulty = 0.03)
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
