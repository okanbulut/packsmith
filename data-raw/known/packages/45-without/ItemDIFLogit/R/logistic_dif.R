#' Logistic regression tests for differential item functioning
#'
#' Compare three nested logistic regression models for each dichotomous item.
#'
#' @param responses A data frame or matrix of item responses, coded 0 or 1,
#'   with one respondent per row. Missing responses are allowed.
#' @param group A vector identifying the two groups, with one value per respondent.
#' @param focal The value identifying the focal group.
#' @param match An optional numeric ability-matching score. If NULL, the total
#'   across all items, including the tested item, is used.
#' @param alpha Significance level for each unadjusted test, strictly between
#'   zero and one.
#' @return A data frame with one row per item, its analysis sample size,
#'   likelihood-ratio statistics, p-values, flags, Nagelkerke pseudo-R-squared
#'   increases, interaction-model coefficients, and fitting status. The focal
#'   versus reference odds ratio at score x is the exponential of the group
#'   coefficient plus x times the interaction coefficient.
#' @details Respondents missing group or a supplied matching score are removed.
#'   When the default total is used, respondents missing any response are also
#'   removed; otherwise, missing responses are removed item by item. Complete-case
#'   analysis may be biased when missingness is informative. The models assume
#'   independent respondents, a suitable matching score, and a linear score effect
#'   on log odds. Separation or other fitting problems leave affected results
#'   missing. Tests are not adjusted for multiple comparisons.
#' @examples
#' n <- 250
#' ability <- stats::rnorm(n)
#' group <- sample(c("reference", "focal"), n, replace = TRUE)
#' responses <- sapply(seq_len(3), function(j) {
#'   stats::rbinom(n, 1, stats::plogis(ability - j / 4))
#' })
#' colnames(responses) <- paste0("item", seq_len(ncol(responses)))
#' result <- logistic_dif(responses, group, "focal", match = ability)
#' @export
logistic_dif <- function(responses, group, focal, match = NULL, alpha = 0.05) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.")
  }
  if (nrow(responses) < 1L || ncol(responses) < 1L) {
    stop("responses must contain at least one respondent and one item.")
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      (is.numeric(x) || is.logical(x)) && is.null(dim(x))
    }, logical(1))
    if (!all(valid_columns)) stop("Every response column must be numeric or logical.")
  } else if (!is.numeric(responses) && !is.logical(responses)) {
    stop("responses must contain numeric or logical values.")
  }
  responses <- as.matrix(responses)
  if (any(!is.na(responses) & !(responses %in% c(0, 1)))) {
    stop("Responses must be coded 0 or 1, or be missing.")
  }
  n_resp <- nrow(responses)
  if (!is.atomic(group) || !is.null(dim(group)) || length(group) != n_resp) {
    stop("group must be a vector with one value per respondent.")
  }
  if (length(focal) != 1L || is.na(focal)) {
    stop("focal must be one nonmissing group value.")
  }
  group_values <- as.character(group)
  focal_value <- as.character(focal)
  levels_present <- unique(group_values[!is.na(group_values)])
  if (length(levels_present) != 2L || !(focal_value %in% levels_present)) {
    stop("group must have exactly two nonmissing values, including focal.")
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a number strictly between 0 and 1.")
  }
  if (is.null(match)) {
    scores <- rowSums(responses)
  } else {
    if (!is.numeric(match) || !is.null(dim(match)) || length(match) != n_resp ||
        any(!is.na(match) & !is.finite(match))) {
      stop("match must be a numeric vector of finite values or missing values, one per respondent.")
    }
    scores <- match
  }

  items <- colnames(responses)
  if (is.null(items)) items <- paste0("item", seq_len(ncol(responses)))
  empty_names <- is.na(items) | !nzchar(items)
  items[empty_names] <- paste0("item", which(empty_names))
  k <- ncol(responses)
  out <- data.frame(
    item = items, n = integer(k),
    uniform_chisq = rep(NA_real_, k), uniform_p = rep(NA_real_, k),
    uniform_flag = rep(NA, k),
    nonuniform_chisq = rep(NA_real_, k), nonuniform_p = rep(NA_real_, k),
    nonuniform_flag = rep(NA, k),
    overall_chisq = rep(NA_real_, k), overall_p = rep(NA_real_, k),
    uniform_delta_r2 = rep(NA_real_, k), nonuniform_delta_r2 = rep(NA_real_, k),
    overall_delta_r2 = rep(NA_real_, k),
    group_log_odds = rep(NA_real_, k), interaction_log_odds = rep(NA_real_, k),
    status = rep("ok", k), stringsAsFactors = FALSE
  )

  for (i in seq_len(k)) {
    keep <- !is.na(group_values) & !is.na(scores) & !is.na(responses[, i])
    y <- as.numeric(responses[keep, i])
    x <- scores[keep]
    g <- as.integer(group_values[keep] == focal_value)
    n <- length(y)
    out$n[i] <- n
    if (n == 0L || length(unique(g)) < 2L) {
      out$status[i] <- "insufficient data or only one group"
      next
    }
    if (any(vapply(0:1, function(v) length(unique(y[g == v])) < 2L, logical(1)))) {
      out$status[i] <- "separation: a group has only one response category"
      next
    }

    center <- mean(x)
    scale <- stats::sd(x)
    if (!is.finite(center) || !is.finite(scale) || scale <= 0) {
      out$status[i] <- "matching score has no usable variation"
      next
    }
    z <- (x - center) / scale
    if (any(!is.finite(z))) {
      out$status[i] <- "matching score cannot be scaled"
      next
    }
    d <- data.frame(y = y, z = z, g = g)
    design2 <- cbind(1, z, g)
    if (qr(design2)$rank < ncol(design2)) {
      out$status[i] <- "rank-deficient group model"
      next
    }

    directions <- lapply(0:1, function(v) .itemdif_separation_directions(x[g == v], y[g == v]))
    if ((directions[[1]][1] && directions[[2]][1]) ||
        (directions[[1]][2] && directions[[2]][2])) {
      out$status[i] <- "separation in group model"
      next
    }

    fit1 <- .itemdif_fit(y ~ z, d)
    fit2 <- .itemdif_fit(y ~ z + g, d)
    if (!fit1$ok || !fit2$ok) {
      out$status[i] <- "nonconvergence or numerical separation in score or group model"
      next
    }
    ll1 <- as.numeric(stats::logLik(fit1$model))
    ll2 <- as.numeric(stats::logLik(fit2$model))
    if (!is.finite(ll1) || !is.finite(ll2)) {
      out$status[i] <- "nonfinite model likelihood"
      next
    }
    rate <- mean(y)
    ll0 <- sum(y * log(rate) + (1 - y) * log1p(-rate))
    r1 <- .itemdif_r2(ll1, ll0, n)
    r2 <- .itemdif_r2(ll2, ll0, n)
    out$uniform_chisq[i] <- max(0, 2 * (ll2 - ll1))
    out$uniform_p[i] <- stats::pchisq(out$uniform_chisq[i], df = 1, lower.tail = FALSE)
    out$uniform_flag[i] <- out$uniform_p[i] < alpha
    out$uniform_delta_r2[i] <- r2 - r1

    design3 <- cbind(1, z, g, z * g)
    if (qr(design3)$rank < ncol(design3)) {
      out$status[i] <- "rank-deficient interaction model"
      next
    }
    if (any(unlist(directions))) {
      out$status[i] <- "separation in interaction model"
      next
    }
    fit3 <- .itemdif_fit(y ~ z * g, d)
    if (!fit3$ok) {
      out$status[i] <- "nonconvergence or numerical separation in interaction model"
      next
    }
    ll3 <- as.numeric(stats::logLik(fit3$model))
    coefficients <- stats::coef(fit3$model)
    if (!is.finite(ll3) || any(!is.finite(coefficients))) {
      out$status[i] <- "nonfinite interaction-model likelihood or coefficients"
      next
    }
    r3 <- .itemdif_r2(ll3, ll0, n)

    reference <- difR::difLogistic(
      Data = matrix(y, ncol = 1L), group = g, focal.name = 1,
      match = x, type = "both", criterion = "LRT", alpha = alpha
    )
    overall <- reference$Logistik
    overall_p <- reference$p.value
    if (!is.numeric(overall) || length(overall) != 1L || !is.finite(overall) ||
        !is.numeric(overall_p) || length(overall_p) != 1L || !is.finite(overall_p)) {
      stop("difR::difLogistic did not return a finite Logistik and p.value for item ", items[i], ".")
    }
    expected <- max(0, 2 * (ll3 - ll1))
    if (abs(overall - expected) > 1e-5 * (1 + abs(expected))) {
      stop("The difR overall statistic disagrees with the fitted model likelihoods for item ", items[i], ".")
    }
    out$nonuniform_chisq[i] <- max(0, 2 * (ll3 - ll2))
    out$nonuniform_p[i] <- stats::pchisq(out$nonuniform_chisq[i], df = 1, lower.tail = FALSE)
    out$nonuniform_flag[i] <- out$nonuniform_p[i] < alpha
    out$overall_chisq[i] <- max(0, overall)
    out$overall_p[i] <- overall_p
    out$nonuniform_delta_r2[i] <- r3 - r2
    out$overall_delta_r2[i] <- r3 - r1
    out$interaction_log_odds[i] <- unname(coefficients["z:g"] / scale)
    out$group_log_odds[i] <- unname(coefficients["g"] - coefficients["z:g"] * center / scale)
  }
  out
}

#' @noRd
.itemdif_separation_directions <- function(x, y) {
  c(max(x[y == 0]) <= min(x[y == 1]),
    max(x[y == 1]) <= min(x[y == 0]))
}

#' @noRd
.itemdif_fit <- function(formula, data) {
  numerical_problem <- FALSE
  model <- withCallingHandlers(
    stats::glm(formula, data = data, family = stats::binomial(),
               control = stats::glm.control(epsilon = 1e-8, maxit = 100)),
    warning = function(w) {
      message <- conditionMessage(w)
      if (grepl("did not converge|fitted probabilities numerically 0 or 1 occurred|algorithm stopped", message)) {
        numerical_problem <<- TRUE
        if (grepl("did not converge", message)) warning("A logistic model did not converge within 100 iterations.", call. = FALSE)
        invokeRestart("muffleWarning")
      }
    }
  )
  list(model = model, ok = isTRUE(model$converged) && !numerical_problem &&
         all(is.finite(stats::coef(model))))
}

#' @noRd
.itemdif_r2 <- function(log_likelihood, null_log_likelihood, n) {
  -expm1(2 * (null_log_likelihood - log_likelihood) / n) /
    -expm1(2 * null_log_likelihood / n)
}
