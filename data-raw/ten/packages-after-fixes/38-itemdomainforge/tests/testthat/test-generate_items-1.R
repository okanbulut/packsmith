test_that("generate_items expands aspects and templates in the specified order", {
  domain <- "wellbeing"
  aspects <- c("sleep", "rest")
  templates <- c("How does {aspect} affect {domain}?", "Is {aspect} part of {domain}?")
  result <- generate_items(domain, aspects, templates)

  # Hand expansion: both templates for sleep, then both templates for rest.
  expect_identical(unname(result$item_id), c("item_1", "item_2", "item_3", "item_4"))
  expect_identical(unname(result$domain), c("wellbeing", "wellbeing", "wellbeing", "wellbeing"))
  expect_identical(unname(result$aspect), c("sleep", "sleep", "rest", "rest"))
  expect_identical(unname(result$template), c(templates[1], templates[2], templates[1], templates[2]))
  expect_identical(unname(result$question), c(
    "How does sleep affect wellbeing?",
    "Is sleep part of wellbeing?",
    "How does rest affect wellbeing?",
    "Is rest part of wellbeing?"
  ))
})

test_that("missing, empty and unsupported inputs produce errors", {
  expect_error(generate_items())
  expect_error(generate_items(domain = ""))
  expect_error(generate_items(domain = "wellbeing", aspects = c("sleep", "")))
  expect_error(generate_items(domain = "wellbeing", templates = c("Question about {aspect}?", "")))
  expect_error(generate_items(domain = "wellbeing", templates = "Question about {other}?"))
  expect_error(generate_items(domain = "wellbeing", templates = "{aspect}: {other}?"))
})
