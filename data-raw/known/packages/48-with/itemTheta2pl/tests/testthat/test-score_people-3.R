test_that('EAP scores and posterior SDs match mirt at fixed item parameters', {
  set.seed(4203)
  pars <- data.frame(item = c('A', 'B', 'C', 'D'), a = c(0.8, 1.2, 1.6, 1.0), b = c(-1.0, -0.2, 0.5, 1.1))
  responses <- rbind(mixed = c(1, 0, 1, 0), all_correct = c(1, 1, 1, 1), all_wrong = c(0, 0, 0, 0), partial = c(NA, 1, 0, NA))
  colnames(responses) <- pars$item

  # Build a mirt model without estimating its supplied item parameters.
  training <- as.matrix(expand.grid(A = 0:1, B = 0:1, C = 0:1, D = 0:1))
  values <- mirt::mirt(training, 1, itemtype = '2PL', pars = 'values', verbose = FALSE)
  for (j in seq_len(nrow(pars))) {
    values$value[values$item == pars$item[j] & values$name == 'a1'] <- pars$a[j]
    # mirt uses plogis(a*theta + d), with d = -a*b and no 1.7 multiplier.
    values$value[values$item == pars$item[j] & values$name == 'd'] <- -pars$a[j] * pars$b[j]
  }
  values$est <- FALSE
  model <- mirt::mirt(training, 1, itemtype = '2PL', pars = values, technical = list(NCYCLES = 1), verbose = FALSE)
  model_items <- methods::getMethod('coef', 'SingleGroupClass', where = asNamespace('mirt'))(model, simplify = TRUE)$items
  expect_equal(as.numeric(model_items[, 'a1']), pars$a, tolerance = 0.002)
  expect_equal(as.numeric(model_items[, 'd']), -pars$a * pars$b, tolerance = 0.002)

  reference <- mirt::fscores(model, method = 'EAP', response.pattern = responses, full.scores = TRUE, full.scores.SE = TRUE, quadpts = 33, theta_lim = c(-4, 4), mean = 0, cov = matrix(1))
  got <- score_people(responses[, c('D', 'B', 'A', 'C')], pars)
  expect_equal(as.character(got$person), rownames(responses))
  expect_equal(as.numeric(got$theta), as.numeric(reference[, 'F1']), tolerance = 0.002)
  expect_equal(as.numeric(got$se), as.numeric(reference[, 'SE_F1']), tolerance = 0.002)
  expect_true(all(is.finite(got$theta)))
  expect_true(all(is.finite(got$se)))
})
