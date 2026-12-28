test_that("transition probabilities agree with TraMineR", {
  sequences <- list(c("A", "A", "B", "C", "A"),
                    c("A", "B", "B", "C", "B"),
                    c("C", "B", "A", "A", "B"),
                    c("B", "C", "C", "A", "B"))
  states <- c("A", "B", "C")
  seqdata <- TraMineR::seqdef(as.data.frame(do.call(rbind, sequences)),
                             alphabet = states, states = states)
  reference <- TraMineR::seqtrate(seqdata, weighted = FALSE, lag = 1)
  dimnames(reference) <- list(states, states)
  result <- transition_model(sequences)

  expect_setequal(rownames(result$probability), states)
  expect_setequal(colnames(result$probability), states)
  expect_equal(unname(result$probability[states, states]),
               unname(reference[states, states]), tolerance = 0.002)
})
