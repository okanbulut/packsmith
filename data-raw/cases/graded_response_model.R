list(
  method = "graded_response_model",
  title = "Graded response model",
  definition = "The probability of answering in category k or higher is 1 / (1 + exp(-a * (theta - b_k))). A category's probability is the difference between two neighbours. The thresholds b_k rise with k. No constant 1.7.",
  cases = list(
    list(
      name = "Category probabilities of one item, by hand",
      data = quote({
        a <- 1.2
        b <- c(-1, 0, 1.5)
        theta <- 0.5
      }),
      truth = c(probability = c(0.1419, 0.2125, 0.4142, 0.2315)),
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
      truth = c(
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
    )
  ),
  warnings = c(
    "The graded response and the partial credit model give similar curves but other parameters. Do not compare thresholds between them.",
    "Categories that nobody chose shift the numbering of the thresholds. Report them.",
    "The lowest category may be coded 0 or 1. Both must give the same result."
  ),
  questions = c("Should empty categories be merged with a warning, or stop with an error? The draft has no such case yet."),
  sources = "Samejima (1969), Psychometrika Monograph Supplement."
)
