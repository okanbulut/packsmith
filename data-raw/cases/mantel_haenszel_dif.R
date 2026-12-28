list(
  method = "mantel_haenszel_dif",
  title = "Mantel-Haenszel DIF",
  definition = "People are matched on the total score, including the studied item. The common odds ratio is sum(A * D / N) / sum(B * C / N) over the scores, where A and B are the right and wrong answers of the reference group, C and D those of the focal group. ETS delta is -2.35 * log(odds ratio). The test has the continuity correction. All items count for the total score: no purification unless asked for.",
  cases = list(
    list(
      name = "Three items, by hand",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong",
        group = "the group of each person: reference or focal"
      ),
      asks = c(
        odds_ratio = "Mantel-Haenszel common odds ratio of the item named studied, above 1 if the item is easier for the reference group",
        delta = "ETS delta of that item, negative if it is harder for the focal group",
        chi_squared = "Mantel-Haenszel chi-squared of that item, with the continuity correction"
      ),
      data = quote({
        # Each row is a pattern of answers, with the number of people in each group.
        patterns <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0), c(0, 0, 1),
                          c(1, 1, 0), c(1, 0, 1), c(0, 1, 1), c(1, 1, 1))
        reference <- c(5, 10, 10, 10, 10, 15, 15, 25)
        focal <- c(15, 12, 13, 5, 20, 10, 10, 15)
        x <- rbind(patterns[rep(1:8, reference), ], patterns[rep(1:8, focal), ])
        colnames(x) <- c("a", "b", "studied")
        group <- rep(c("reference", "focal"), c(100, 100))
      }),
      truth = list(odds_ratio = 2.8, delta = -2.35 * log(2.8), chi_squared = 6.4414),
      within = 0.001,
      working = "Only scores 1 and 2 count. Score 1: reference 10 right and 20 wrong, focal 5 and 25. Score 2: 30 and 10 against 20 and 20. (10 * 25 / 60 + 30 * 20 / 80) / (20 * 5 / 60 + 10 * 20 / 80) = 11.667 / 4.167 = 2.8. Expected right answers of the reference group: 7.5 and 25, variances 2.8602 and 4.7468. (|40 - 32.5| - 0.5)^2 / 7.6070 = 6.4414. Without the correction of 0.5 it would be 7.3945.",
      right = list(
        "own formulas" = function(d) {
          s <- rowSums(d$x); y <- d$x[, 3]; r <- d$group == "reference"; top <- bottom <- a <- e <- v <- 0
          for (k in 1:2) {
            A <- sum(y[r & s == k]); B <- sum(1 - y[r & s == k]); C <- sum(y[!r & s == k]); D <- sum(1 - y[!r & s == k]); N <- A + B + C + D
            top <- top + A * D / N; bottom <- bottom + B * C / N; a <- a + A; e <- e + (A + B) * (A + C) / N
            v <- v + (A + B) * (C + D) * (A + C) * (B + D) / (N^2 * (N - 1))
          }
          c(top / bottom, -2.35 * log(top / bottom), (abs(a - e) - 0.5)^2 / v)
        },
        "stats::mantelhaen.test" = function(d) {
          s <- rowSums(d$x); k <- s %in% 1:2
          m <- mantelhaen.test(table(d$group[k] == "focal", d$x[k, 3] == 0, s[k]))
          c(m$estimate, -2.35 * log(m$estimate), m$statistic)
        },
        "difR::difMH" = function(d) {
          m <- difR::difMH(d$x, d$group, "focal"); c(m$alphaMH[3], -2.35 * log(m$alphaMH[3]), m$MH[3])
        }
      ),
      wrong = list(
        "groups swapped" = function(d) {
          m <- difR::difMH(d$x, d$group, "reference"); c(m$alphaMH[3], -2.35 * log(m$alphaMH[3]), m$MH[3])
        },
        "without matching" = function(d) {
          t <- table(d$group == "focal", d$x[, 3] == 0); o <- t[1, 1] * t[2, 2] / (t[1, 2] * t[2, 1])
          c(o, -2.35 * log(o), chisq.test(t)$statistic)
        },
        "matching score without the item" = function(d) {
          s <- rowSums(d$x[, 1:2]); m <- mantelhaen.test(table(d$group == "focal", d$x[, 3] == 0, s))
          c(m$estimate, -2.35 * log(m$estimate), m$statistic)
        },
        "no correction, without saying so" = function(d) {
          m <- difR::difMH(d$x, d$group, "focal", correct = FALSE); c(m$alphaMH[3], -2.35 * log(m$alphaMH[3]), m$MH[3])
        }
      )
    ),
    list(
      name = "Groups of different ability, one item with DIF",
      given = c(
        x = "answers, with people in rows and items in columns, 1 for right and 0 for wrong",
        group = "the group of each person: reference or focal"
      ),
      asks = c(
        odds_ratio = "Mantel-Haenszel common odds ratio of items i1 and i10, above 1 if the item is easier for the reference group"
      ),
      data = quote({
        # Rasch model. The focal group is less able, and item 1 is 0.8 harder for it.
        set.seed(5)
        n <- 1500
        group <- rep(c("reference", "focal"), each = n)
        theta <- rnorm(2 * n) - 0.7 * (group == "focal")
        difficulty <- c(0, seq(-1.5, 1.5, length.out = 19))
        shift <- 0.8 * (group == "focal")
        x <- sapply(1:20, function(j) {
          (runif(2 * n) < plogis(theta - difficulty[j] - shift * (j == 1))) * 1
        })
        colnames(x) <- paste0("i", 1:20)
      }),
      truth = list(odds_ratio = c(2.562, 1.023)),
      within = 0.01,
      working = "No calculation by hand: R itself and difR agree. The true odds ratios are exp(0.8) = 2.23 for i1 and 1 for i10, within sampling error.",
      right = list(
        "stats::mantelhaen.test" = function(d) {
          s <- rowSums(d$x); k <- s %in% 1:19
          sapply(c(1, 10), function(j) mantelhaen.test(table(d$group[k] == "focal", d$x[k, j] == 0, s[k]))$estimate)
        },
        "difR::difMH" = function(d) difR::difMH(d$x, d$group, "focal")$alphaMH[c(1, 10)]
      ),
      wrong = list(
        "without matching" = function(d) sapply(c(1, 10), function(j) {
          t <- table(d$group == "focal", d$x[, j] == 0); t[1, 1] * t[2, 2] / (t[1, 2] * t[2, 1])
        }),
        "groups swapped" = function(d) difR::difMH(d$x, d$group, "reference")$alphaMH[c(1, 10)]
      )
    )
  ),
  warnings = c(
    "State the direction. Here an odds ratio above 1, and a negative delta, mean that the item is harder for the focal group.",
    "The studied item belongs in the matching score, also when other items with DIF are removed from it (purification).",
    "Few people per score, or scores with only one group, carry no information. They must be left out without an error.",
    "The method finds uniform DIF. If an item favours one group at low and the other at high ability, the two can cancel out."
  ),
  decisions = c(
    "Should the continuity correction be on by default?" =
      "Yes.",
    "Should purification be on by default?" =
      "No."
  ),
  sources = c("Mantel and Haenszel (1959), Journal of the National Cancer Institute.", "Holland and Thayer (1988), in Test Validity, edited by Wainer and Braun.")
)
