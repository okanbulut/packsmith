test_that("single-measure ICCs and intervals match irr", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())

    test <- c(4, 7, 5, 10, 12, 8, 15, 11, 17, 14, 20, 18)
    retest <- c(5, 6, 7, 11, 10, 10, 16, 13, 15, 17, 19, 21)
    settings <- list(
      ICC1 = c(model = "oneway", type = "consistency"),
      ICC2 = c(model = "twoway", type = "agreement"),
      ICC3 = c(model = "twoway", type = "consistency")
    )

    for (kind in names(settings)) {
      for (level in c(0.90, 0.95)) {
        actual <- test_retest(test, retest, icc_type = kind, conf_level = level)
        reference <- irr::icc(cbind(test, retest),
          model = settings[[kind]][["model"]],
          type = settings[[kind]][["type"]], unit = "single",
          conf.level = level)
        expect_equal(unname(actual$icc[c("estimate", "lower", "upper")]),
          c(reference$value, reference$lbound, reference$ubound),
          tolerance = 1e-5, info = paste(kind, level))
        expect_equal(actual$icc_type, kind)
        expect_equal(actual$conf_level, level)
        expect_equal(actual$n, length(test))
        expect_equal(actual$n_excluded, 0)
      }
    }

    default <- test_retest(test, retest)
    reference <- irr::icc(cbind(test, retest), model = "twoway",
      type = "agreement", unit = "single", conf.level = 0.95)
    expect_equal(unname(default$icc[c("estimate", "lower", "upper")]),
      c(reference$value, reference$lbound, reference$ubound), tolerance = 1e-5)
    expect_equal(default$icc_type, "ICC2")
    expect_equal(default$conf_level, 0.95)
  })
})
