# A test case with a known answer, made for packsmith. Logistic
# regression DIF: A large difference.
# No calculation by hand: R itself and difR agree. The change is above
# 0.07, so the difference is large (C). By the limits of Zumbo and
# Thomas it would be moderate.
test_that("known answer: A large difference", {
  given <- local({
    set.seed(13)
    group <- rep(c("reference", "focal"), each = 400)
    theta <- rnorm(800)
    x <- sapply(1:10, function(j) {
        (runif(800) < plogis(1.3 * (theta - (j - 5)/4 * (j > 1) - 1.6 * (j == 1) * (group == 
            "focal")))) * 1
    })
    colnames(x) <- paste0("i", 1:10)
    list(x = x, group = group)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- logistic_dif(responses = x, group = group, focal = "focal")
    item <- match("i1", result$item)
    list(r2_change = result$delta_nagelkerke_r2[item], size = match(result$magnitude[item], c("A", "B", "C")))
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(r2_change = "change in Nagelkerke's R squared for item i1, for both kinds of DIF together", size = "size of DIF for i1 by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C)")
  answer <- list(r2_change = 0.1612, size = 3)
  within <- list(r2_change = 0.001, size = 0.5)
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
