test_that("missing actions break transitions and terminal states have NA rows", {
  sequences <- list(c("A", NA, "B"), c("A", "B"), c("B", NA, "A"),
                    "C", NA_character_, character(), c("B", "A", "B"))
  result <- transition_model(sequences)
  states <- c("A", "B", "C")

  # Only A->B twice and B->A once are observed; C has no outgoing pair.
  expected_counts <- matrix(c(0, 2, 0, 1, 0, 0, 0, 0, 0), 3, 3, byrow = TRUE)
  expected_probabilities <- matrix(c(0, 1, 0, 1, 0, 0, NA, NA, NA),
                                   3, 3, byrow = TRUE)
  expect_setequal(rownames(result$count), states)
  expect_setequal(colnames(result$count), states)
  expect_setequal(rownames(result$probability), states)
  expect_setequal(colnames(result$probability), states)
  expect_equal(unname(result$count[states, states]), expected_counts)
  expect_equal(unname(result$probability[states, states]), expected_probabilities)
  expect_identical(result$n_transitions, 3L)
})
