test_that("group counts and proportions agree with CTT", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)

    responses <- data.frame(
      I1 = c("A", "A", "B", "B", "B", "C", "A", "A", "A", "A", "B", "C"),
      I2 = c("A", "B", "B", "C", "C", "C", "A", "A", "B", "C", "C", "C")
    )
    key <- c("A", "C")
    scores <- seq_len(nrow(responses))

    result <- distractor_analysis(responses, key = key, scores = scores, n_groups = 2)

    # Pad the reference data so its lowest and highest quartiles match the two groups.
    ref_responses <- rbind(responses, responses)
    ref_scores <- as.matrix(c(1:6, 19:24, 7:18))
    ref_p <- CTT::distractorAnalysis(ref_responses, key, scores = ref_scores,
                                     nGroups = 4, validResp = "fromItem", pTable = TRUE)
    ref_n <- CTT::distractorAnalysis(ref_responses, key, scores = ref_scores,
                                     nGroups = 4, validResp = "fromItem", pTable = FALSE)

    groups <- result$groups
    expect_equal(nrow(groups), 2L)
    low <- groups[groups$min_score == 1 & groups$max_score == 6, , drop = FALSE]
    high <- groups[groups$min_score == 7 & groups$max_score == 12, , drop = FALSE]
    expect_equal(nrow(low), 1L)
    expect_equal(nrow(high), 1L)
    expect_equal(as.numeric(c(low$n_students, high$n_students)), c(6, 6))

    for (item in names(responses)) {
      for (option in c("A", "B", "C")) {
        for (side in c("lower", "upper")) {
          group_id <- if (side == "lower") low$group else high$group
          actual <- result$proportions[
            result$proportions$item == item &
              result$proportions$group == group_id &
              result$proportions$option == option, , drop = FALSE]
          rp <- ref_p[[item]][ref_p[[item]]$key == option, side]
          rn <- ref_n[[item]][ref_n[[item]]$key == option, side]
          expect_equal(nrow(actual), 1L)
          expect_equal(length(rp), 1L)
          expect_equal(length(rn), 1L)
          expect_equal(as.numeric(actual$n_answered), 6)
          expect_equal(as.numeric(actual$count), as.numeric(rn))
          expect_equal(as.numeric(actual$proportion), as.numeric(rp), tolerance = 1e-12)
        }
      }
    }
  })
})
