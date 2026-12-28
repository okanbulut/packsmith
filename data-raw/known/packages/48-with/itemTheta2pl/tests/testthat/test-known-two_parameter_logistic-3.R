# A test case with a known answer, made for packsmith. Two-parameter
# logistic model: Two thousand people, eight items.
# No calculation by hand: mirt and ltm differ by at most 0.001. All are
# within 0.14 of the true values, as expected with two thousand people.
test_that("known answer: Two thousand people, eight items", {
  given <- local({
    set.seed(11)
    a <- c(0.7, 0.9, 1.1, 1.3, 1.5, 1.7, 1, 1.4)
    b <- c(-1.5, 1, -0.5, 0.5, 0, -1, 1.5, 0.8)
    theta <- rnorm(2000)
    x <- sapply(1:8, function(j) (runif(2000) < plogis(a[j] * (theta - b[j]))) * 1)
    colnames(x) <- paste0("i", 1:8)
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    # The 2PL model is used without the 1.7 constant.
    if (is.null(colnames(x))) colnames(x) <- paste0("item", seq_len(ncol(x)))
    fit <- fit_2pl(responses = x)
    parameters <- fit$item_parameters[match(colnames(x), fit$item_parameters$item), ]
    list(a = parameters$a, b = parameters$b)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(a = "discrimination of each item", b = "difficulty of each item, not the intercept")
  answer <- list(a = c(0.686, 0.992, 1.046, 1.185, 1.396, 1.758, 0.943, 1.414), b = c(-1.47, 0.869, -0.371, 0.485, 0.024, -0.959, 1.576, 0.812))
  within <- list(a = 0.05, b = 0.05)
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
