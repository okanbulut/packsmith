list(
  method = "classical_item_analysis",
  title = "Classical item analysis",
  definition = "Difficulty: proportion of right answers. Discrimination: correlation of the item with the total of the other items (corrected), or the proportion right in the group with the highest totals minus that in the group with the lowest. How many people belong to these groups has no default: the person has to choose. Missing answers are left out.",
  cases = list(
    list(
      name = "Ten people, five items, by hand",
      data = quote({
        x <- rbind(c(1, 1, 1, 1, 1), c(1, 1, 1, 1, 0), c(1, 1, 1, 0, 1), c(1, 1, 1, 0, 0),
                   c(1, 1, 0, 1, 0), c(1, 1, 0, 0, 0), c(1, 0, 1, 0, 0), c(1, 0, 0, 0, 0),
                   c(0, 1, 0, 0, 0), c(0, 0, 0, 0, 0))
        colnames(x) <- paste0("i", 1:5)
      }),
      truth = c(
        difficulty = c(0.8, 0.7, 0.5, 0.3, 0.2),
        corrected_r = c(0.4729, 0.4193, 0.5071, 0.4193, 0.4729),
        upper_minus_lower_with_27_percent = c(2, 2, 3, 2, 2) / 3,
        upper_minus_lower_with_50_percent = c(0.4, 0.6, 0.6, 0.6, 0.4)
      ),
      within = 0.001,
      working = "For i3, the five people who were right have a mean of 2.6 on the other items, the others 1.4. The standard deviation of these scores is 1.1832 (divided by n). (2.6 - 1.4) * sqrt(0.5 * 0.5) / 1.1832 = 0.5071. 27% of ten people is 2.7, so three in each group: totals 5, 4, 4 against 1, 1, 0. With 50% it is five in each.",
      right = list(
        "own formulas" = function(d) {
          x <- d$x; total <- rowSums(x); o <- order(-total)
          c(colMeans(x), sapply(1:5, function(j) cor(x[, j], total - x[, j])),
            colMeans(x[o[1:3], ]) - colMeans(x[o[8:10], ]), colMeans(x[o[1:5], ]) - colMeans(x[o[6:10], ]))
        },
        "psych::alpha and tables" = function(d) {
          s <- psych::alpha(d$x)$item.stats; t <- rowSums(d$x)
          c(s$mean, s$r.drop, apply(d$x, 2, function(i) mean(i[t >= 4]) - mean(i[t <= 1])),
            apply(d$x, 2, function(i) mean(i[t >= 3]) - mean(i[t <= 2])))
        },
        "CTT::itemAnalysis" = function(d) {
          s <- CTT::itemAnalysis(as.data.frame(d$x), pBisFlag = FALSE, bisFlag = FALSE)$itemReport
          t <- rowSums(d$x)
          c(s$itemMean, s$pBis, apply(d$x, 2, function(i) mean(i[t >= 4]) - mean(i[t <= 1])),
            apply(d$x, 2, function(i) mean(i[t >= 3]) - mean(i[t <= 2])))
        }
      ),
      wrong = list(
        "total still contains the item" = function(d) {
          t <- rowSums(d$x)
          c(colMeans(d$x), cor(d$x, t), apply(d$x, 2, function(i) mean(i[t >= 4]) - mean(i[t <= 1])),
            apply(d$x, 2, function(i) mean(i[t >= 3]) - mean(i[t <= 2])))
        },
        "always 27%, whatever was asked for" = function(d) {
          x <- d$x; t <- rowSums(x); index <- colMeans(x[1:3, ]) - colMeans(x[8:10, ])
          c(colMeans(x), sapply(1:5, function(j) cor(x[, j], t - x[, j])), index, index)
        }
      )
    ),
    list(
      name = "Missing answers, and an item that everyone gets right",
      data = quote({
        x <- cbind(i1 = c(1, 1, 1, 1, 1, 1), i2 = c(1, 1, 1, 0, 0, NA),
                   i3 = c(1, 1, 0, 1, 0, 0), i4 = c(1, NA, 0, 0, 0, 1))
      }),
      truth = c(difficulty = c(1, 0.6, 0.5, 0.4), corrected_r_of_i1 = NA),
      within = 0.001,
      working = "Difficulty is the proportion among those who answered: 3 of 5 for i2 and 2 of 5 for i4. The correlation of i1 does not exist, because everyone has the same score. It is missing, not 0, and not an error.",
      right = list(
        "own formulas" = function(d) c(colMeans(d$x, na.rm = TRUE), cor(d$x[1:5, 1], c(2, 2, 1, 1, 0))),
        "psych::describe" = function(d) c(psych::describe(d$x)$mean, cor(d$x[, 1], rowSums(d$x[, -1]), use = "complete.obs"))
      ),
      wrong = list(
        "counts missing answers as wrong" = function(d) { x <- d$x; x[is.na(x)] <- 0; c(colMeans(x), NA) },
        "drops people with a missing answer" = function(d) c(colMeans(na.omit(d$x)), NA),
        "gives 0 for the correlation" = function(d) c(colMeans(d$x, na.rm = TRUE), 0)
      )
    )
  ),
  warnings = c(
    "Say whether the correlation is corrected. Without the correction it is too high, most of all in short tests.",
    "People with the same total score at the border of the groups make the index depend on the order of the data. Include all of them, or say how ties are broken.",
    "The share of 27% goes back to Kelley (1939), but not everyone agrees with it. A package must ask for the share, and not pick one silently.",
    "In achievement tests an omitted answer often counts as wrong. Do that only if the person asks for it."
  ),
  decisions = c(
    "Should a missing answer count as wrong by default, or be left out?" =
      "It is left out.",
    "Are 27% the right default for the upper and lower groups?" =
      "No. There is no default that everyone would agree to, so the person has to choose."
  ),
  sources = "Kelley (1939), Journal of Educational Psychology, on the 27% groups."
)
