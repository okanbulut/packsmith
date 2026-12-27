test_that("incomplete respondents are removed and counted", {
  set.seed(2051)
  n <- 300L
  latent <- rnorm(n)
  responses <- sapply(c(0.75, 0.70, 0.65, 0.60, 0.55), function(a) {
    as.integer(a * latent + sqrt(1 - a^2) * rnorm(n) > 0)
  })
  colnames(responses) <- paste0("item", seq_len(ncol(responses)))
  incomplete <- responses
  incomplete[1, 1] <- NA
  incomplete[2, 2] <- NA
  incomplete[2, 3] <- NA
  incomplete[3, 4] <- NA
  complete <- incomplete[stats::complete.cases(incomplete), , drop = FALSE]

  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    reports <- character()
    set.seed(2052)
    printed <- capture.output(
      actual <- withCallingHandlers(
        ordinal_parallel(incomplete, iterations = 10, percentile = 0.95),
        message = function(m) {
          reports <<- c(reports, conditionMessage(m))
          invokeRestart("muffleMessage")
        },
        warning = function(w) {
          reports <<- c(reports, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
    )
    set.seed(2052)
    expected <- ordinal_parallel(complete, iterations = 10, percentile = 0.95)

    expect_equal(actual$n_factors, expected$n_factors)
    expect_equal(actual$scree, expected$scree, tolerance = 1e-8)

    # The plan does not specify whether the count is printed, signaled,
    # or returned as additional metadata.
    extra <- actual[setdiff(names(actual), c("n_factors", "scree"))]
    report_text <- paste(c(printed, reports, unlist(extra)), collapse = " ")
    expect_match(report_text, "(?<![0-9])3(?![0-9])", perl = TRUE)
  })
})

test_that("analysis stops when only one complete respondent remains", {
  set.seed(2053)
  responses <- matrix(sample(0:1, 100, replace = TRUE), ncol = 5)
  responses[-1, 1] <- NA
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    set.seed(2054)
    expect_error(ordinal_parallel(responses, iterations = 10, percentile = 0.95))
  })
})
