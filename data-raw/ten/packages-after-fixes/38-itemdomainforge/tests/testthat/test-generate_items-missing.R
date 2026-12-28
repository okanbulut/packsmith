test_that("generate_items rejects NA in each input", {
  expect_error(generate_items(domain = NA_character_))
  expect_error(generate_items(domain = "wellbeing", aspects = c("sleep", NA_character_)))
  expect_error(generate_items(domain = "wellbeing", templates = c("Question about {aspect}?", NA_character_)))
})
