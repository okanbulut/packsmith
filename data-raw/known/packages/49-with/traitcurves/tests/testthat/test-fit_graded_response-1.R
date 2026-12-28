test_that('graded-response estimates agree with DMAR and are invariant to code shifts', {
  set.seed(8124)
  n <- 2200L
  a <- c(1.0, 1.2, 0.9, 1.1, 1.3)
  b <- rbind(c(-1.1, 0, 1.1), c(-1.2, -0.1, 1.0),
             c(-1.0, 0.1, 1.2), c(-1.3, -0.2, 0.9),
             c(-0.9, 0.2, 1.3))
  theta <- rnorm(n)
  responses <- as.data.frame(vapply(seq_along(a), function(i) {
    cumulative <- outer(theta, b[i, ], function(z, cut) 1 / (1 + exp(-a[i] * (z - cut))))
    u <- runif(n)
    as.integer(rowSums(cumulative > u))
  }, integer(n)))
  names(responses) <- paste0('item', seq_along(a))
  responses$item1 <- c(0L, 2L, 3L, 4L)[responses$item1 + 1L]
  categories <- setNames(rep(list(0:3), length(a)), names(responses))
  categories$item1 <- 0:4
  categories$item2 <- 0:4

  warnings <- character()
  fit <- withCallingHandlers(
    fit_graded_response(responses, categories = categories),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart('muffleWarning')
    }
  )
  warning_text <- paste(warnings, collapse = ' ')
  expect_true(grepl('item1', warning_text, fixed = TRUE))
  expect_true(grepl('item2', warning_text, fixed = TRUE))
  expect_true(grepl('(?<![[:alnum:]_])1(?![[:alnum:]_])', warning_text, perl = TRUE))
  expect_true(grepl('(?<![[:alnum:]_])4(?![[:alnum:]_])', warning_text, perl = TRUE))

  for (item in names(responses)) {
    map <- fit$category_map[fit$category_map$item == item, , drop = FALSE]
    codes <- categories[[item]]
    map <- map[match(as.character(codes), as.character(map$original_category)), , drop = FALSE]
    expect_equal(as.character(map$original_category), as.character(codes))
    observed <- codes %in% responses[[item]]
    expect_equal(as.logical(map$observed), observed)
    expect_equal(as.integer(map$fitted_category[observed]), seq_len(sum(observed)))
  }

  reference <- DMAR::irt_grm(responses, metric = 'logistic')
  for (item in names(responses)) {
    got <- fit$item_parameters[fit$item_parameters$item == item, , drop = FALSE]
    got <- got[order(got$category), , drop = FALSE]
    ref <- reference[reference$item == item, , drop = FALSE]
    ref <- ref[order(ref$category), , drop = FALSE]
    expect_equal(as.integer(got$category), seq_len(nrow(ref) + 1L))
    expect_true(is.na(got$threshold[1L]))
    # DMAR uses a polychoric normal-ogive approximation and a 1.702
    # conversion; this fit uses logistic marginal maximum likelihood.
    expect_lt(max(abs(got$threshold[-1L] - ref$b)), 0.30)
    expect_lt(max(abs(got$discrimination[-1L] - ref$a)), 0.38)
  }

  shifted <- as.data.frame(lapply(responses, function(x) x + 1L))
  shifted_categories <- lapply(categories, function(x) x + 1L)
  shifted_fit <- suppressWarnings(fit_graded_response(shifted, categories = shifted_categories))
  for (item in names(responses)) {
    p <- fit$item_parameters[fit$item_parameters$item == item, , drop = FALSE]
    q <- shifted_fit$item_parameters[shifted_fit$item_parameters$item == item, , drop = FALSE]
    p <- p[order(p$category), , drop = FALSE]
    q <- q[order(q$category), , drop = FALSE]
    expect_equal(p$category, q$category)
    expect_equal(p$threshold, q$threshold, tolerance = 0.001)
    expect_equal(p$discrimination, q$discrimination, tolerance = 0.001)
    m <- fit$category_map[fit$category_map$item == item, , drop = FALSE]
    s <- shifted_fit$category_map[shifted_fit$category_map$item == item, , drop = FALSE]
    m <- m[order(as.numeric(as.character(m$original_category))), , drop = FALSE]
    s <- s[order(as.numeric(as.character(s$original_category))), , drop = FALSE]
    expect_equal(as.numeric(as.character(s$original_category)), as.numeric(as.character(m$original_category)) + 1)
    expect_equal(s$fitted_category, m$fitted_category)
    expect_equal(s$observed, m$observed)
  }
})
