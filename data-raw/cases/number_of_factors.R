list(
  method = "number_of_factors",
  title = "Number of factors by parallel analysis",
  definition = "Compare the eigenvalues of the correlations with those of random data of the same size, and count from the first one until one is not larger. Here: eigenvalues of all the variance (principal components, Horn's rule), and the 95th percentile of the random ones.",
  cases = list(
    list(
      name = "One trait, eight binary items, four data sets",
      given = c(
        data = "a list of four data sets, each with people in rows and items in columns, 1 for right and 0 for wrong"
      ),
      asks = c(
        number = "number of factors by parallel analysis for each of the four data sets"
      ),
      data = quote({
        data <- lapply(1:4, function(seed) {
          set.seed(seed)
          loadings <- seq(0.5, 0.8, length.out = 8)
          trait <- rnorm(800)
          x <- sapply(loadings, function(l) (l * trait + sqrt(1 - l^2) * rnorm(800) > 0) * 1)
          colnames(x) <- paste0("i", 1:8)
          x
        })
      }),
      truth = list(number = c(1, 1, 1, 1)),
      within = 0.5,
      working = "The data were made with one trait.",
      right = list(
        "own parallel analysis" = function(d) sapply(d$data, function(x) {
          set.seed(1); chance <- replicate(100, eigen(cor(apply(x, 2, sample)), only.values = TRUE)$values)
          which(eigen(cor(x))$values <= apply(chance, 1, quantile, 0.95))[1] - 1
        }),
        "psych::fa.parallel, components" = function(d) sapply(d$data, function(x) { set.seed(1); psych::fa.parallel(x, fa = "pc", n.iter = 50, quant = 0.95, plot = FALSE)$ncomp })
      ),
      wrong = list(
        "factor eigenvalues of tetrachoric correlations" = function(d) sapply(d$data, function(x) { set.seed(1); psych::fa.parallel(x, fa = "fa", cor = "tet", n.iter = 20, plot = FALSE)$nfact }),
        "counts all larger ones, not only the first ones" = function(d) sapply(d$data, function(x) {
          set.seed(1); o <- psych::fa.parallel(x, fa = "fa", n.iter = 20, plot = FALSE); sum(o$fa.values > o$fa.sim)
        })
      )
    ),
    list(
      name = "One weak trait, twenty items",
      given = c(
        x = "answers, with people in rows and items in columns, from 0 to 3"
      ),
      asks = c(
        number = "number of factors by parallel analysis"
      ),
      data = quote({
        set.seed(8)
        trait <- rnorm(500)
        x <- sapply(1:20, function(j) findInterval(0.45 * trait + sqrt(1 - 0.45^2) * rnorm(500), c(-1, 0, 1)))
        colnames(x) <- paste0("i", 1:20)
      }),
      truth = list(number = 1),
      within = 0.5,
      working = "The data were made with one trait. Several eigenvalues are larger than 1 by chance alone.",
      right = list(
        "own parallel analysis" = function(d) {
          set.seed(1); chance <- replicate(100, eigen(cor(apply(d$x, 2, sample)), only.values = TRUE)$values)
          which(eigen(cor(d$x))$values <= apply(chance, 1, quantile, 0.95))[1] - 1
        },
        "psych::fa.parallel, components" = function(d) { set.seed(1); psych::fa.parallel(d$x, fa = "pc", n.iter = 50, quant = 0.95, plot = FALSE)$ncomp }
      ),
      wrong = list("eigenvalues larger than 1" = function(d) sum(eigen(cor(d$x))$values > 1))
    ),
    list(
      name = "Two traits that correlate 0.3, ordinal items",
      given = c(
        x = "answers, with people in rows and items in columns, from 0 to 3"
      ),
      asks = c(
        number = "number of factors by parallel analysis"
      ),
      data = quote({
        set.seed(9)
        first <- rnorm(600)
        second <- 0.3 * first + sqrt(1 - 0.3^2) * rnorm(600)
        x <- sapply(1:12, function(j) {
          findInterval(0.65 * (if (j <= 6) first else second) + sqrt(1 - 0.65^2) * rnorm(600), c(-1, 0, 1))
        })
        colnames(x) <- paste0("i", 1:12)
      }),
      truth = list(number = 2),
      within = 0.5,
      working = "The data were made with two traits.",
      right = list(
        "own parallel analysis" = function(d) {
          set.seed(1); chance <- replicate(100, eigen(cor(apply(d$x, 2, sample)), only.values = TRUE)$values)
          which(eigen(cor(d$x))$values <= apply(chance, 1, quantile, 0.95))[1] - 1
        },
        "psych::fa.parallel, components" = function(d) { set.seed(1); psych::fa.parallel(d$x, fa = "pc", n.iter = 50, quant = 0.95, plot = FALSE)$ncomp }
      ),
      wrong = list(
        "counts the first eigenvalue that is not larger too" = function(d) {
          set.seed(1); chance <- replicate(100, eigen(cor(apply(d$x, 2, sample)), only.values = TRUE)$values)
          which(eigen(cor(d$x))$values <= apply(chance, 1, quantile, 0.95))[1]
        }
      )
    )
  ),
  warnings = c(
    "For binary and ordinal items no rule is accepted by everyone. Name the rule, say that it is one of several, and show the eigenvalues next to the number.",
    "Comparing the eigenvalues of common factors, above all with tetrachoric correlations, often gives too many factors in binary data.",
    "Horn's rule can give too few when factors correlate highly or have few items.",
    "Results depend on random numbers. Near the border, two runs can differ.",
    "Eigenvalues larger than 1 is not parallel analysis and gives too many factors in long tests."
  ),
  decisions = c(
    "Is Horn's rule on principal components the right default for binary and ordinal items?" =
      "Perhaps not, but there is no other strong candidate. It stays until a better one is found."
  ),
  sources = "Horn (1965), Psychometrika."
)
