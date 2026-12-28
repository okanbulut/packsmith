# A test case with a known answer, made for packsmith. Logistic
# regression DIF: Uniform DIF in item 1, non-uniform in item 2, none in
# item 3.
# No calculation by hand: R itself, a maximum likelihood search written
# for this and difR agree to four digits. Large values are expected for
# the uniform test of i1 and the non-uniform test of i2 only.
test_that("known answer: Uniform DIF in item 1, non-uniform in item 2, none in item 3", {
  given <- local({
    set.seed(6)
    n <- 600
    group <- rep(c("reference", "focal"), each = n)
    focal <- group == "focal"
    theta <- rnorm(2 * n)
    difficulty <- c(0, 0, 0, seq(-1.2, 1.2, length.out = 9))
    x <- sapply(1:12, function(j) {
        slope <- if (j == 2) 
            ifelse(focal, 0.5, 1.8)
        else 1.2
        (runif(2 * n) < plogis(slope * (theta - difficulty[j] - 0.9 * (j == 1) * focal))) * 
            1
    })
    colnames(x) <- paste0("i", 1:12)
    list(x = x, group = group)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    result <- logistic_dif(responses = x, group = group, focal = "focal")
    items <- match(c("i1", "i2", "i3"), result$item)
    list(uniform = result$uniform_chisq[items], nonuniform = result$nonuniform_chisq[items], r2_change = result$delta_nagelkerke_r2[items], size = match(result$magnitude[items], c("A", "B", "C")))
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(uniform = "likelihood ratio chi-squared for uniform DIF in items i1, i2 and i3: adding the group to the total score", nonuniform = "likelihood ratio chi-squared for non-uniform DIF in these items: adding the product of total score and group to both", r2_change = "change in Nagelkerke's R squared for these items, for both kinds of DIF together", size = "size of DIF for these items by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C)")
  answer <- list(uniform = c(76.4705, 0.2164, 0.6842), nonuniform = c(0.0237, 28.8844, 1.5395), r2_change = c(0.0612, 0.0243, 0.0018), size = c(2, 1, 1))
  within <- list(uniform = 0.02, nonuniform = 0.02, r2_change = 0.001, size = 0.5)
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
