#' Logistic Regression Differential Item Functioning
#'
#' Detect uniform and non-uniform differential item functioning using three
#' nested logistic regression models and report the change in Nagelkerke R-squared.
#'
#' @param responses A data frame or matrix of dichotomous item responses, with
#'   people in rows and items in columns. Values must be 0, 1, or missing.
#' @param group A vector identifying each person's group.
#' @param focal The group value identifying the focal group.
#' @param alpha Significance level for the unadjusted tests; defaults to 0.05.
#' @return A data frame with one row per item and columns item, n,
#'   uniform_chisq, uniform_p, nonuniform_chisq, nonuniform_p,
#'   overall_chisq, overall_p, delta_nagelkerke_r2, and magnitude.
#'   Unreliable model-dependent results are missing, with a warning identifying
#'   the item.
#' @details Complete cases across all items and group are used for every item.
#'   The total score includes the item being tested. The uniform test compares
#'   score plus group with score alone; the non-uniform test adds their
#'   interaction. Each has one degree of freedom. The overall test compares
#'   the interaction model with the score-only model and has two degrees of
#'   freedom. Tests are not adjusted for multiple comparisons. Magnitude is A
#'   when the overall test is not significant or the R-squared change is below
#'   0.035, B for significant changes from 0.035 to below 0.07, and C for
#'   significant changes of at least 0.07. The method assumes independent
#'   responses across people, a suitable total-score matching variable, and
#'   linear score effects on the log-odds scale. Non-uniform DIF can be missed
#'   by the uniform test alone. Small effects can be significant in large samples.
#'   Fits are checked for rank deficiency, convergence, extreme fitted
#'   probabilities, and large standard errors; these checks are conservative.
#' @examples
#' responses <- matrix(sample(0:1, 1200, replace = TRUE), ncol = 4)
#' colnames(responses) <- paste0("item", 1:4)
#' group <- rep(c("reference", "focal"), each = 150)
#' result <- logistic_dif(responses, group, focal = "focal")
#' @export
logistic_dif <- function(responses, group, focal, alpha = 0.05) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame of 0/1 item responses.")
  }
  if (ncol(responses) < 1L || nrow(responses) < 1L) {
    stop("responses must contain at least one person and one item.")
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      (is.numeric(x) || is.logical(x)) && !is.factor(x)
    }, logical(1))
    if (!all(valid_columns)) {
      stop("Every response column must be numeric or logical, coded 0 or 1.")
    }
    responses <- as.matrix(responses)
  }
  if (!is.numeric(responses) && !is.logical(responses)) {
    stop("responses must contain numeric or logical 0/1 values.")
  }
  if (any(!is.na(responses) & (!is.finite(responses) |
                               !(responses %in% c(0, 1))))) {
    stop("Non-missing responses must be 0 or 1.")
  }
  if (!(is.numeric(group) || is.character(group) || is.logical(group) ||
        is.factor(group)) || !is.null(dim(group)) ||
      length(group) != nrow(responses)) {
    stop("group must be a vector with one value per person.")
  }
  if (length(focal) != 1L || is.na(focal) ||
      !(is.numeric(focal) || is.character(focal) || is.logical(focal) ||
        is.factor(focal))) {
    stop("focal must be one non-missing group value.")
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a number strictly between 0 and 1.")
  }
  items <- colnames(responses)
  if (is.null(items)) items <- paste0("item", seq_len(ncol(responses)))
  if (anyNA(items) || any(!nzchar(items)) || anyDuplicated(items)) {
    stop("Item column names must be non-empty and unique.")
  }
  colnames(responses) <- items
  keep <- !is.na(group) & stats::complete.cases(responses)
  responses <- responses[keep, , drop = FALSE]
  group <- as.character(group[keep])
  levels_present <- unique(group)
  if (length(levels_present) != 2L) {
    stop("After complete-case exclusion, group must contain exactly two values.")
  }
  focal <- as.character(focal)
  if (!(focal %in% levels_present)) {
    stop("focal must identify one of the two groups remaining after exclusion.")
  }
  group01 <- as.integer(group == focal)
  score <- rowSums(responses)
  n <- nrow(responses)
  result <- data.frame(
    item = items, n = rep.int(n, length(items)),
    uniform_chisq = NA_real_, uniform_p = NA_real_,
    nonuniform_chisq = NA_real_, nonuniform_p = NA_real_,
    overall_chisq = NA_real_, overall_p = NA_real_,
    delta_nagelkerke_r2 = NA_real_, magnitude = NA_character_,
    stringsAsFactors = FALSE
  )

  for (i in seq_along(items)) {
    dat <- data.frame(y = as.numeric(responses[, i]), score = score,
                      group = group01)
    fits <- list(
      .dif_fit(y ~ score, dat),
      .dif_fit(y ~ score + group, dat),
      .dif_fit(y ~ score * group, dat)
    )
    good <- vapply(fits, function(x) x$ok, logical(1))
    problems <- character()
    if (!all(good)) {
      problems <- c(problems, paste0("unreliable model(s): ",
                                    paste(which(!good), collapse = ", ")))
    }
    run_test <- function(type) {
      ans <- difR::difLogistic(
        Data = responses[, i, drop = FALSE], group = group01,
        focal.name = 1, match = score, type = type, criterion = "LRT",
        alpha = alpha, purify = FALSE, p.adjust.method = NULL,
        save.output = FALSE
      )
      needed <- c("Logistik", "p.value")
      if (type == "both") needed <- c(needed, "deltaR2")
      if (!all(needed %in% names(ans))) {
        stop("difR::difLogistic did not return the expected component(s): ",
             paste(setdiff(needed, names(ans)), collapse = ", "), ".")
      }
      if (any(vapply(ans[needed], length, integer(1)) != 1L)) {
        stop("difR::difLogistic returned an unexpected result length for item ",
             items[i], ".")
      }
      ans
    }
    if (good[1L] && good[2L]) {
      ans <- run_test("udif")
      if (is.finite(ans$Logistik) && ans$Logistik >= 0 &&
          is.finite(ans$p.value) && ans$p.value >= 0 && ans$p.value <= 1) {
        result$uniform_chisq[i] <- ans$Logistik
        result$uniform_p[i] <- ans$p.value
      } else {
        problems <- c(problems, "invalid uniform test result")
      }
    }
    if (good[2L] && good[3L]) {
      ans <- run_test("nudif")
      if (is.finite(ans$Logistik) && ans$Logistik >= 0 &&
          is.finite(ans$p.value) && ans$p.value >= 0 && ans$p.value <= 1) {
        result$nonuniform_chisq[i] <- ans$Logistik
        result$nonuniform_p[i] <- ans$p.value
      } else {
        problems <- c(problems, "invalid non-uniform test result")
      }
    }
    if (good[1L] && good[3L]) {
      ans <- run_test("both")
      if (is.finite(ans$Logistik) && ans$Logistik >= 0 &&
          is.finite(ans$p.value) && ans$p.value >= 0 && ans$p.value <= 1) {
        result$overall_chisq[i] <- ans$Logistik
        result$overall_p[i] <- ans$p.value
      } else {
        problems <- c(problems, "invalid overall test result")
      }
      if (is.finite(ans$deltaR2)) {
        result$delta_nagelkerke_r2[i] <- ans$deltaR2
      } else {
        problems <- c(problems, "invalid R-squared change")
      }
      p <- result$overall_p[i]
      delta <- result$delta_nagelkerke_r2[i]
      if (!is.na(p) && p >= alpha) {
        result$magnitude[i] <- "A"
      } else if (!is.na(p) && !is.na(delta)) {
        result$magnitude[i] <- if (delta < 0.035) "A" else if (delta < 0.07) "B" else "C"
      }
    }
    if (length(problems)) {
      warning("Item ", items[i], ": ", paste(problems, collapse = "; "),
              ". Dependent results are NA.", call. = FALSE)
    }
  }
  result
}

#' @noRd
.dif_fit <- function(formula, data) {
  had_warning <- FALSE
  fit <- withCallingHandlers(
    stats::glm(formula, data = data, family = stats::binomial(),
               control = stats::glm.control(epsilon = 1e-8, maxit = 50)),
    warning = function(w) {
      had_warning <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  coefficients <- stats::coef(fit)
  ok <- !had_warning && isTRUE(fit$converged) && !isTRUE(fit$boundary) &&
    fit$rank == length(coefficients) && fit$df.residual > 0 &&
    all(is.finite(coefficients)) && all(is.finite(fit$fitted.values)) &&
    all(fit$fitted.values > 1e-8 & fit$fitted.values < 1 - 1e-8)
  if (ok) {
    standard_errors <- summary(fit)$coefficients[, 2L]
    ok <- all(is.finite(standard_errors)) && all(standard_errors < 1e4)
  }
  list(ok = ok)
}
