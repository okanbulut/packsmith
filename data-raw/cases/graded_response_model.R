list(
  method = "graded_response_model",
  title = "Graded response model",
  definition = "The probability of answering in category k or higher is 1 / (1 + exp(-a * (theta - b_k))). A category's probability is the difference between two neighbours. The thresholds b_k rise with k. No constant 1.7. Categories of an item that nobody chose are merged: the others are renumbered without a gap, with a warning.",
  cases = list(
    list(
      name = "Category probabilities of one item, by hand",
      given = c(
        a = "discrimination of one item",
        b = "its three thresholds",
        theta = "one ability"
      ),
      asks = c(
        probability = "probability of each of the four categories, from the lowest to the highest"
      ),
      data = quote({
        a <- 1.2
        b <- c(-1, 0, 1.5)
        theta <- 0.5
      }),
      truth = list(probability = c(0.1419, 0.2125, 0.4142, 0.2315)),
      within = 0.001,
      working = "The probabilities of category 1, 2 and 3 or higher are 1 / (1 + exp(-1.8)) = 0.8581, 1 / (1 + exp(-0.6)) = 0.6457 and 1 / (1 + exp(1.2)) = 0.2315. The differences are 0.1419, 0.2125, 0.4142 and 0.2315, together 1.",
      right = list(
        "own formula" = function(d) -diff(c(1, plogis(d$a * (d$theta - d$b)), 0)),
        "catR::Pi" = function(d) catR::Pi(d$theta, rbind(c(d$a, d$b)), model = "GRM", D = 1)$Pi
      ),
      wrong = list(
        "formula of the partial credit model" = function(d) { e <- exp(cumsum(c(0, d$a * (d$theta - d$b)))); e / sum(e) },
        "highest category first" = function(d) rev(-diff(c(1, plogis(d$a * (d$theta - d$b)), 0))),
        "with the constant 1.7" = function(d) -diff(c(1, plogis(1.7 * d$a * (d$theta - d$b)), 0))
      )
    ),
    list(
      name = "Fifteen hundred people, five items with four categories",
      given = c(
        x = "answers, with people in rows and items in columns, from 0 to 3"
      ),
      asks = c(
        a = "discrimination of each item",
        first_threshold = "first threshold of each item",
        second_threshold = "second threshold of each item",
        third_threshold = "third threshold of each item"
      ),
      data = quote({
        set.seed(12)
        a <- c(0.9, 1.2, 1.5, 1.8, 1.1)
        b <- cbind(c(-1.5, -1.2, -0.8, -1, -1.8), c(0, 0.1, 0.3, 0, -0.4), c(1.4, 1.2, 1.3, 1, 1.1))
        theta <- rnorm(1500)
        x <- sapply(1:5, function(j) {
          u <- runif(1500)
          (u < plogis(a[j] * (theta - b[j, 1]))) + (u < plogis(a[j] * (theta - b[j, 2]))) + (u < plogis(a[j] * (theta - b[j, 3])))
        })
        colnames(x) <- paste0("i", 1:5)
      }),
      truth = list(
        a = c(0.940, 1.044, 1.384, 1.891, 1.079), first_threshold = c(-1.492, -1.277, -0.814, -0.975, -1.768),
        second_threshold = c(-0.007, 0.152, 0.366, -0.008, -0.348), third_threshold = c(1.433, 1.314, 1.289, 0.984, 1.158)
      ),
      within = 0.05,
      working = "No calculation by hand: mirt and ltm agree. All are within 0.16 of the true values, as expected with 1500 people.",
      right = list(
        "mirt" = function(d) mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")],
        "ltm::grm" = function(d) coef(ltm::grm(as.data.frame(d$x), control = list(GHk = 41)))[, c(4, 1:3)]
      ),
      wrong = list(
        "generalized partial credit model" = function(d) mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "gpcm", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")],
        "intercepts instead of thresholds" = function(d) mirt::coef(mirt::mirt(as.data.frame(d$x), 1, "graded", verbose = FALSE), simplify = TRUE)$items[, c("a1", "d1", "d2", "d3")]
      )
    ),
    list(
      name = "A category that nobody chose",
      given = c(
        x = "answers, with people in rows and items in columns, from 0 to 3. Nobody chose 2 in i2"
      ),
      asks = c(
        a = "discrimination of each item",
        first_threshold = "first threshold of each item",
        second_threshold = "second threshold of each item",
        third_threshold = "third threshold of each item, and a missing value where an item has only two"
      ),
      data = quote({
        # The data of the second case, but in i2 nobody chose 2: the scores are 0, 1 and 3.
        set.seed(12)
        a <- c(0.9, 1.2, 1.5, 1.8, 1.1)
        b <- cbind(c(-1.5, -1.2, -0.8, -1, -1.8), c(0, 0.1, 0.3, 0, -0.4), c(1.4, 1.2, 1.3, 1, 1.1))
        theta <- rnorm(1500)
        x <- sapply(1:5, function(j) {
          u <- runif(1500)
          (u < plogis(a[j] * (theta - b[j, 1]))) + (u < plogis(a[j] * (theta - b[j, 2]))) + (u < plogis(a[j] * (theta - b[j, 3])))
        })
        x[x[, 2] == 2, 2] <- 3
        colnames(x) <- paste0("i", 1:5)
      }),
      truth = list(
        a = c(0.943, 1.020, 1.364, 1.911, 1.081), first_threshold = c(-1.488, -1.296, -0.822, -0.970, -1.765),
        second_threshold = c(-0.006, 0.159, 0.369, -0.008, -0.348), third_threshold = c(1.430, NA, 1.301, 0.980, 1.155)
      ),
      within = 0.05,
      also = quote({
        renumber <- function(x, tell = TRUE) {
          for (j in seq_len(ncol(x))) {
            used <- sort(unique(x[, j]))
            if (tell && any(diff(used) > 1)) warning("Item ", colnames(x)[j], " has a category that nobody chose. The others were renumbered.")
            x[, j] <- match(x[, j], used) - 1
          }
          as.data.frame(x)
        }
      }),
      warns = "categor",
      working = "No calculation by hand: mirt and ltm agree after i2 is renumbered from 0, 1, 3 to 0, 1, 2. i2 then has two thresholds, close to its first two in the second case. The package has to warn.",
      right = list(
        "renumbered, then mirt" = function(d) mirt::coef(mirt::mirt(d$renumber(d$x), 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")],
        "renumbered, then ltm::grm" = function(d) {
          k <- coef(ltm::grm(d$renumber(d$x), control = list(GHk = 41)))
          t(sapply(k, function(k) c(k[length(k)], k[1:2], if (length(k) == 4) k[3] else NA)))
        }
      ),
      wrong = list(
        "renumbered without a warning" = function(d) mirt::coef(mirt::mirt(d$renumber(d$x, FALSE), 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")],
        "leaves a gap at the second threshold" = function(d) {
          k <- mirt::coef(mirt::mirt(d$renumber(d$x), 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")]
          k[2, 3:4] <- k[2, 4:3]; k
        },
        "leaves out the item" = function(d) {
          k <- mirt::coef(mirt::mirt(d$renumber(d$x)[, -2], 1, "graded", verbose = FALSE), IRTpars = TRUE, simplify = TRUE)$items[, c("a", "b1", "b2", "b3")]
          k[c(1, NA, 2:4), ]
        }
      )
    )
  ),
  warnings = c(
    "The graded response and the partial credit model give similar curves but other parameters. Do not compare thresholds between them.",
    "After categories are renumbered, the thresholds have new meanings. The warning has to name the items and the categories.",
    "The lowest category may be coded 0 or 1. Both must give the same result."
  ),
  decisions = c(
    "Should empty categories be merged with a warning, or stop with an error?" =
      "Merged with a warning: the categories that were chosen are renumbered without a gap."
  ),
  sources = "Samejima (1969), Psychometrika Monograph Supplement."
)
