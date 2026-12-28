#' Simulate item responses
#'
#' Simulate conditionally independent responses from a unidimensional IRT model.
#'
#' @param theta Numeric vector of person abilities; all values must be finite.
#' @param model One of "1PL", "2PL", "3PL", "GRM", or "GPCM".
#' @param items Data frame with one row per item. Dichotomous models require a
#'   numeric difficulty column b. All models require a positive discrimination
#'   column a, except that 1PL defaults to 1 when a is absent. For 1PL, a must
#'   be common to all items. The 3PL model also requires a guessing column g.
#'   Polytomous models require a list-column d of numeric threshold vectors.
#' @param D Positive finite logistic scaling constant, defaulting to 1.
#' @return An integer matrix with persons in rows and items in columns.
#'   Responses start at zero; dichotomous responses are zero or one.
#' @details For GRM, thresholds must be nondecreasing within each item.
#'   For GPCM, thresholds are category step difficulties and need not be ordered.
#'   An item with one threshold has two categories and is simulated as the
#'   equivalent dichotomous logistic model. Missing abilities and required item
#'   parameters are not permitted. Set the random seed before calling the
#'   function when reproducibility is needed.
#' @examples
#' items <- data.frame(a = c(1, 1.2), b = c(-0.5, 0.5))
#' simulate_responses(c(-1, 0, 1), "2PL", items)
#' @export
simulate_responses <- function(theta, model, items, D = 1) {
  if (!is.numeric(theta) || !is.null(dim(theta)) ||
      length(theta) == 0L || any(!is.finite(theta))) {
    stop("theta must be a nonempty numeric vector of finite abilities.")
  }
  models <- c("1PL", "2PL", "3PL", "GRM", "GPCM")
  if (!is.character(model) || length(model) != 1L ||
      is.na(model) || !model %in% models) {
    stop("model must be one of: 1PL, 2PL, 3PL, GRM, GPCM.")
  }
  if (!is.data.frame(items) || nrow(items) == 0L ||
      anyDuplicated(names(items))) {
    stop("items must be a nonempty data frame with unique column names.")
  }
  if (!is.numeric(D) || length(D) != 1L || !is.finite(D) || D <= 0) {
    stop("D must be a positive finite number.")
  }

  n_items <- nrow(items)
  column <- function(name) {
    x <- items[[name]]
    if (is.null(x) || !is.numeric(x) || !is.null(dim(x)) ||
        length(x) != n_items || any(!is.finite(x))) {
      stop(sprintf("items must contain a finite numeric '%s' column.", name))
    }
    x
  }

  if (model == "1PL" && !"a" %in% names(items)) {
    a <- rep(1, n_items)
  } else {
    a <- column("a")
  }
  if (any(a <= 0)) stop("All item discriminations a must be positive.")
  if (model == "1PL" && any(a != a[1L])) {
    stop("The 1PL model requires a common discrimination across items.")
  }

  args <- list(theta = theta, D = D)
  if (model %in% c("1PL", "2PL", "3PL")) {
    b <- column("b")
    g <- if (model == "3PL") column("g") else rep(0, n_items)
    if (any(g < 0 | g > 1)) {
      stop("Guessing parameters g must be between 0 and 1.")
    }
    args$a.drm <- a
    args$b.drm <- b
    args$g.drm <- g
    args$cats <- rep(2L, n_items)
  } else {
    d <- items[["d"]]
    if (!is.list(d) || is.data.frame(d) || length(d) != n_items) {
      stop("items must contain a list-column d with thresholds for each item.")
    }
    valid_d <- vapply(d, function(x) {
      is.numeric(x) && is.null(dim(x)) && length(x) > 0L &&
        all(is.finite(x))
    }, logical(1))
    if (!all(valid_d)) {
      stop("Each d entry must be a nonempty numeric vector of finite thresholds.")
    }
    if (model == "GRM" && any(vapply(d, function(x) {
      is.unsorted(x, strictly = FALSE)
    }, logical(1)))) {
      stop("GRM thresholds must be nondecreasing within each item.")
    }
    cats <- lengths(d) + 1L
    dichotomous <- cats == 2L
    if (any(dichotomous)) {
      args$a.drm <- a[dichotomous]
      args$b.drm <- vapply(d[dichotomous], function(x) x[1L], numeric(1))
      args$g.drm <- rep(0, sum(dichotomous))
    }
    if (any(!dichotomous)) {
      args$a.prm <- a[!dichotomous]
      args$d.prm <- d[!dichotomous]
      args$pr.model <- rep(model, sum(!dichotomous))
    }
    args$cats <- cats
  }

  result <- do.call(irtQ::simdat, args)
  if (!is.matrix(result) || !identical(dim(result), c(length(theta), n_items))) {
    stop("irtQ::simdat returned a response matrix with unexpected dimensions.")
  }
  storage.mode(result) <- "integer"
  dimnames(result) <- list(names(theta), rownames(items))
  result
}
