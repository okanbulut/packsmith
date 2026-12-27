test_that("DINA recovers generating parameters and skills", {
  set.seed(32145)
  q <- rbind(do.call(rbind, rep(list(diag(3)), 5)),
             c(1, 1, 0), c(1, 0, 1), c(0, 1, 1))
  colnames(q) <- paste0("skill", seq_len(ncol(q)))
  rownames(q) <- paste0("item", seq_len(nrow(q)))
  gs <- cbind(guess = rep(0.10, nrow(q)), slip = rep(0.12, nrow(q)))

  sim <- CDM::sim.din(N = 1800, q.matrix = q, guess = gs[, "guess"], slip = gs[, "slip"])
  responses <- as.matrix(sim$dat)
  skills <- as.matrix(sim$alpha)
  rownames(responses) <- paste0("person", seq_len(nrow(responses)))
  colnames(responses) <- rownames(q)
  fit <- fit_dina(responses, q)

  ip <- fit$item_parameters[match(rownames(q), fit$item_parameters$item), ]
  expect_equal(as.numeric(ip$guess), gs[, "guess"], tolerance = 0.065, ignore_attr = TRUE)
  expect_equal(as.numeric(ip$slip), gs[, "slip"], tolerance = 0.065, ignore_attr = TRUE)

  m <- fit$mastery
  person_index <- match(m$person, rownames(responses))
  skill_index <- match(m$skill, colnames(q))
  expect_equal(nrow(m), nrow(responses) * ncol(q))
  expect_false(anyNA(person_index))
  expect_false(anyNA(skill_index))
  expect_equal(anyDuplicated(paste(m$person, m$skill)), 0L)
  truth <- skills[cbind(person_index, skill_index)]
  expect_gt(mean(m$mastered == truth), 0.90)
  expect_equal(as.integer(m$mastered), as.integer(m$mastery_probability >= 0.5))
})
