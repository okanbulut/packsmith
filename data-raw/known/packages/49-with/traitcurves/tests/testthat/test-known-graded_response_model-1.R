# A test case with a known answer, made for packsmith. Graded response
# model: Category probabilities of one item, by hand.
# The probabilities of category 1, 2 and 3 or higher are 1 / (1 +
# exp(-1.8)) = 0.8581, 1 / (1 + exp(-0.6)) = 0.6457 and 1 / (1 +
# exp(1.2)) = 0.2315. The differences are 0.1419, 0.2125, 0.4142 and
# 0.2315, together 1.
test_that("known answer: Category probabilities of one item, by hand", {
  given <- local({
    a <- 1.2
    b <- c(-1, 0, 1.5)
    theta <- 0.5
    list(a = a, b = b, theta = theta)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    fit <- list(
      item_parameters = data.frame(item = rep("item1", 4), category = 1:4, threshold = c(NA_real_, b), discrimination = rep(a, 4)),
      category_map = data.frame(item = rep("item1", 4), original_category = 1:4, fitted_category = 1:4, observed = rep(TRUE, 4))
    )
    result <- plot_graded_response(fit, item = "item1", theta = theta)
    list(probability = result$probability[order(result$category)])
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(probability = "probability of each of the four categories, from the lowest to the highest")
  answer <- list(probability = c(0.1419, 0.2125, 0.4142, 0.2315))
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
