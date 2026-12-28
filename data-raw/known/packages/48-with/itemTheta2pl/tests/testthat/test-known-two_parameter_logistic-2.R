# A test case with a known answer, made for packsmith. Two-parameter
# logistic model: Ability of three people from known items (EAP).
# The items have a = 1, 1.5, 0.8, 2 and b = -1, 0, 0.5, 1. EAP is the
# mean, and SD the standard deviation, of the ability given the
# answers, with a standard normal prior. The integrals were calculated
# numerically with integrate(). catR agrees.
test_that("known answer: Ability of three people from known items (EAP)", {
  given <- local({
    a <- c(1, 1.5, 0.8, 2)
    b <- c(-1, 0, 0.5, 1)
    x <- rbind(c(1, 1, 0, 0), c(1, 1, 1, 1), c(0, 0, 0, 0))
    colnames(x) <- paste0("i", 1:4)
    list(a = a, b = b, x = x)
  })
  warned <- character()
  value <- withCallingHandlers(with(given, {
    # Written for this package:
    # The 2PL model is used without the 1.7 constant.
    colnames(x) <- paste0("item", seq_along(a))
    parameters <- data.frame(item = colnames(x), a = a, b = b)
    scores <- score_people(responses = x, item_parameters = parameters)
    list(eap = scores$theta, sd = scores$se)
    # End of what was written for this package.
  }), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  about <- list(eap = "ability of each person by EAP, with a standard normal prior", sd = "standard deviation of the posterior distribution of each person")
  answer <- list(eap = c(0.1545, 1.3549, -1.0727), sd = c(0.6577, 0.683, 0.756))
  within <- list(eap = 0.005, sd = 0.005)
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
