# A test case with a known answer, made for packsmith. Two-parameter
# logistic model: One item: probability and information.
# 1 / (1 + exp(1.5 * 1.5)) = 0.0953. The information is a^2 * p * (1 -
# p), so 2.25 * 0.25 = 0.5625 at theta = b.
test_that("known answer: One item: probability and information", {
  given <- local({
    a <- 1.5
    b <- 0.5
    theta <- c(-1, 0.5, 2)
    list(a = a, b = b, theta = theta)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    # The 2PL model is used without the 1.7 constant.
    parameters <- data.frame(item = "item1", a = a, b = b)
    curves <- plot_item_curves(item_parameters = parameters, theta = theta)
    list(probability = curves$probability[match(theta, curves$theta)])
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(probability = "probability of a right answer at each ability")
  answer <- list(probability = c(0.0953, 0.5, 0.9047))
  within <- list(probability = 0.001)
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
