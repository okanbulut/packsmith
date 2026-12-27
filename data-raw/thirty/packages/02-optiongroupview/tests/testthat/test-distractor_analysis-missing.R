test_that("calculated scores exclude students with any missing response", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    responses <- data.frame(
      I1 = c("B", "B", "B", "A", "A", "A", "A", NA),
      I2 = c("B", "B", "B", "A", "A", "A", NA, "A")
    )
    result <- distractor_analysis(responses, key = c("A", "A"), n_groups = 2)
    groups <- result$groups
    expect_equal(nrow(groups), 2L)
    low <- groups[groups$min_score == 0 & groups$max_score == 0, , drop = FALSE]
    high <- groups[groups$min_score == 2 & groups$max_score == 2, , drop = FALSE]
    expect_equal(nrow(low), 1L)
    expect_equal(nrow(high), 1L)
    expect_equal(as.numeric(c(low$n_students, high$n_students)), c(3, 3))

    for (item in names(responses)) {
      for (side in c("low", "high")) {
        group_id <- if (side == "low") low$group else high$group
        chosen <- if (side == "low") "B" else "A"
        rows <- result$proportions[result$proportions$item == item &
                                     result$proportions$group == group_id, , drop = FALSE]
        selected <- rows[rows$option == chosen, , drop = FALSE]
        expect_equal(nrow(selected), 1L)
        expect_true(all(rows$n_answered == 3))
        expect_equal(as.numeric(selected$count), 3)
        expect_equal(as.numeric(selected$proportion), 1)
        expect_equal(sum(rows$count), 3)
      }
    }
  })
})

test_that("supplied scores use item-specific denominators and exclude missing scores", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    responses <- data.frame(
      I1 = c("A", "B", NA, "A", "A", "B", "A", "B", "C"),
      I2 = c("B", "B", "A", NA, NA, NA, NA, NA, "C")
    )
    scores <- c(1:8, NA)
    result <- distractor_analysis(responses, scores = scores, n_groups = 2)
    groups <- result$groups
    expect_equal(nrow(groups), 2L)
    low <- groups[groups$min_score == 1 & groups$max_score == 4, , drop = FALSE]
    high <- groups[groups$min_score == 5 & groups$max_score == 8, , drop = FALSE]
    expect_equal(nrow(low), 1L)
    expect_equal(nrow(high), 1L)
    expect_equal(as.numeric(c(low$n_students, high$n_students)), c(4, 4))

    expected <- data.frame(
      item = c("I1", "I1", "I2", "I2", "I1", "I1"),
      side = c("low", "low", "low", "low", "high", "high"),
      option = c("A", "B", "A", "B", "A", "B"),
      count = c(2, 1, 1, 2, 2, 2),
      denominator = c(3, 3, 3, 3, 4, 4)
    )
    for (i in seq_len(nrow(expected))) {
      group_id <- if (expected$side[i] == "low") low$group else high$group
      actual <- result$proportions[
        result$proportions$item == expected$item[i] &
          result$proportions$group == group_id &
          result$proportions$option == expected$option[i], , drop = FALSE]
      expect_equal(nrow(actual), 1L)
      expect_equal(as.numeric(actual$count), expected$count[i])
      expect_equal(as.numeric(actual$n_answered), expected$denominator[i])
      expect_equal(as.numeric(actual$proportion),
                   expected$count[i] / expected$denominator[i], tolerance = 1e-12)
    }
    empty <- result$proportions[result$proportions$item == "I2" &
                                  result$proportions$group == high$group, , drop = FALSE]
    expect_gt(nrow(empty), 0L)
    expect_true(all(empty$n_answered == 0))
    expect_true(all(empty$count == 0))
    expect_true(all(is.na(empty$proportion)))
  })
})
