test_that("missing actions break patterns and empty respondents are excluded", {
  sequences <- list(c("A", NA, "B"), c("A", "B"), c("A", NA, "A"),
                    c(NA_character_, NA_character_), character())
  result <- common_patterns(sequences, n = 1:2)

  # Three respondents have observed actions: A occurs 4 times in 3,
  # B occurs twice in 2, and only the second respondent has adjacent AB.
  keys <- vapply(result$pattern, paste, collapse = ">", FUN.VALUE = character(1))
  expected <- c("A", "B", "A>B")
  expect_length(keys, length(expected))
  expect_setequal(keys, expected)
  i <- match(expected, keys)
  expect_equal(result$n[i], c(1, 1, 2))
  expect_equal(result$occurrences[i], c(4, 2, 1))
  expect_equal(result$respondents[i], c(3, 2, 1))
  expect_equal(result$proportion[i], c(3, 2, 1) / 3)
})
