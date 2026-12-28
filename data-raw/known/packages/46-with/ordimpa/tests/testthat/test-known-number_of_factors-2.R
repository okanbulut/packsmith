# A test case with a known answer, made for packsmith. Number of
# factors by parallel analysis: One weak trait, twenty items.
# The data were made with one trait. Several eigenvalues are larger
# than 1 by chance alone.
test_that("known answer: One weak trait, twenty items", {
  given <- local({
    set.seed(8)
    trait <- rnorm(500)
    x <- sapply(1:20, function(j) findInterval(0.45 * trait + sqrt(1 - 0.45^2) * rnorm(500), 
        c(-1, 0, 1)))
    colnames(x) <- paste0("i", 1:20)
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    set.seed(1)
    result <- parallel_dimensions(x, n_iter = 50)
    cat("Horn's principal-component parallel analysis with polychoric correlations is one of several rules for categorical data. It can underestimate dimensions when factors are highly correlated or have few items; borderline results can vary between runs.\n")
    print(list(number = result$n_factors, eigenvalues = result$eigenvalues))
    list(number = result$n_factors)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(number = "number of factors by parallel analysis")
  answer <- list(number = 1)
  within <- list(number = 0.5)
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
