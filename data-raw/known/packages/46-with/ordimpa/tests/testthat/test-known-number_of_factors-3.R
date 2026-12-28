# A test case with a known answer, made for packsmith. Number of
# factors by parallel analysis: Two traits that correlate 0.3, ordinal
# items.
# The data were made with two traits.
test_that("known answer: Two traits that correlate 0.3, ordinal items", {
  given <- local({
    set.seed(9)
    first <- rnorm(600)
    second <- 0.3 * first + sqrt(1 - 0.3^2) * rnorm(600)
    x <- sapply(1:12, function(j) {
        findInterval(0.65 * (if (j <= 6) 
            first
        else second) + sqrt(1 - 0.65^2) * rnorm(600), c(-1, 0, 1))
    })
    colnames(x) <- paste0("i", 1:12)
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
  answer <- list(number = 2)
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
