# A test case with a known answer, made for packsmith. Graded response
# model: A category that nobody chose.
# No calculation by hand: mirt and ltm agree after i2 is renumbered
# from 0, 1, 3 to 0, 1, 2. i2 then has two thresholds, close to its
# first two in the second case. The package has to warn.
test_that("known answer: A category that nobody chose", {
  given <- local({
    set.seed(12)
    a <- c(0.9, 1.2, 1.5, 1.8, 1.1)
    b <- cbind(c(-1.5, -1.2, -0.8, -1, -1.8), c(0, 0.1, 0.3, 0, -0.4), c(1.4, 1.2, 1.3, 
        1, 1.1))
    theta <- rnorm(1500)
    x <- sapply(1:5, function(j) {
        u <- runif(1500)
        (u < plogis(a[j] * (theta - b[j, 1]))) + (u < plogis(a[j] * (theta - b[j, 2]))) + 
            (u < plogis(a[j] * (theta - b[j, 3])))
    })
    x[x[, 2] == 2, 2] <- 3
    colnames(x) <- paste0("i", 1:5)
    list(x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    if (is.null(colnames(x))) colnames(x) <- paste0("item", seq_len(ncol(x)))
    items <- colnames(x)
    categories <- setNames(rep(list(0:3), length(items)), items)
    fit <- fit_graded_response(x, categories = categories)
    p <- fit$item_parameters
    a <- vapply(items, function(it) p$discrimination[match(it, p$item)], numeric(1))
    threshold <- function(k) vapply(items, function(it) {
      q <- p[p$item == it, , drop = FALSE]
      q$threshold[match(k, q$category)]
    }, numeric(1))
    list(a = unname(a), first_threshold = unname(threshold(2)), second_threshold = unname(threshold(3)), third_threshold = unname(threshold(4)))
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(a = "discrimination of each item", first_threshold = "first threshold of each item", second_threshold = "second threshold of each item", third_threshold = "third threshold of each item, and a missing value where an item has only two")
  answer <- list(a = c(0.943, 1.02, 1.364, 1.911, 1.081), first_threshold = c(-1.488, -1.296, -0.822, -0.97, -1.765), second_threshold = c(-0.006, 0.159, 0.369, -0.008, -0.348), third_threshold = c(1.43, NA, 1.301, 0.98, 1.155))
  within <- list(a = 0.05, first_threshold = 0.05, second_threshold = 0.05, third_threshold = 0.05)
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
  expect(any(grepl("categor", warned, ignore.case = TRUE)),
         "The numbers are right, but there was no warning about the categories.")
})
