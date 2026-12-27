test_that("observed polychoric factor eigenvalues agree with paK", {
  set.seed(1041)
  n <- 600L
  latent <- rnorm(n)
  loadings <- c(0.75, 0.70, 0.65, 0.60, 0.55, 0.50)
  responses <- sapply(loadings, function(a) {
    as.integer(a * latent + sqrt(1 - a^2) * rnorm(n) > 0)
  })
  colnames(responses) <- paste0("item", seq_len(ncol(responses)))

  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    set.seed(1042)
    actual <- ordinal_parallel(responses, iterations = 10, percentile = 0.95)
    reference <- cdmTools::paK(
      dat = responses, R = 10, fa = "fa", cor = "tet",
      cutoff = 95, fm = "minres", plot = FALSE, verbose = FALSE,
      seed = 1042
    )

    # With one correlation and extraction variant, the first row is
    # the observed spectrum; columns correspond to factor numbers.
    expected <- as.numeric(unlist(reference$e.values[1, ], use.names = FALSE))
    expect_equal(actual$scree$factor, seq_len(ncol(responses)))
    expect_length(expected, ncol(responses))
    expect_equal(as.numeric(actual$scree$observed), expected, tolerance = 0.1)
  })
})
