# A test case with a known answer, made for packsmith. Number of
# factors by parallel analysis: One trait, eight binary items, four
# data sets.
# The data were made with one trait.
test_that("known answer: One trait, eight binary items, four data sets", {
  given <- local({
    data <- lapply(1:4, function(seed) {
        set.seed(seed)
        loadings <- seq(0.5, 0.8, length.out = 8)
        trait <- rnorm(800)
        x <- sapply(loadings, function(l) (l * trait + sqrt(1 - l^2) * rnorm(800) > 0) * 
            1)
        colnames(x) <- paste0("i", 1:8)
        x
    })
    list(data = data)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    set.seed(1)
    results <- lapply(data, function(x) parallel_dimensions(x, n_iter = 50))
    cat("Horn's principal-component parallel analysis with tetrachoric correlations is one of several rules for categorical data. It can underestimate dimensions when factors are highly correlated or have few items; borderline results can vary between runs.\n")
    for (i in seq_along(results)) {
      cat("Data set", i, "\n")
      print(list(number = results[[i]]$n_factors, eigenvalues = results[[i]]$eigenvalues))
    }
    list(number = vapply(results, function(z) z$n_factors, integer(1)))
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(number = "number of factors by parallel analysis for each of the four data sets")
  answer <- list(number = c(1, 1, 1, 1))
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
