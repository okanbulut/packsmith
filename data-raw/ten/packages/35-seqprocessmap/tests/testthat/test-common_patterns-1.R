test_that("common patterns match hand counts", {
  sequences <- list(c("A", "B", "A", "B"),
                    c("A", NA, "B", "A", "B"),
                    c("B", "B"), c(NA_character_, NA_character_),
                    character())
  result <- common_patterns(sequences, n = 1:3)

  # Three respondents have observed actions. Across them: A=4, B=6;
  # AB=3, BA=2, BB=1; ABA=1, BAB=2 occurrences.
  # Their respective respondent counts are 2, 3, 2, 2, 1, 1, 2.
  keys <- vapply(result$pattern, paste, collapse = ">", FUN.VALUE = character(1))
  expected <- c("A", "B", "A>B", "B>A", "B>B", "A>B>A", "B>A>B")
  expect_length(keys, length(expected))
  expect_setequal(keys, expected)
  i <- match(expected, keys)
  expect_equal(result$n[i], c(1, 1, 2, 2, 2, 3, 3))
  expect_equal(result$occurrences[i], c(4, 6, 3, 2, 1, 1, 2))
  expect_equal(result$respondents[i], c(2, 3, 2, 2, 1, 1, 2))
  expect_equal(result$proportion[i], c(2, 3, 2, 2, 1, 1, 2) / 3)
  expect_true(all(diff(result$occurrences) <= 0))
})
