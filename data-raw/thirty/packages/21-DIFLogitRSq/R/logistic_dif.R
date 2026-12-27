#' Logistic regression DIF with Nagelkerke R-squared changes
#'
#' Tests uniform, non-uniform and overall differential item functioning using
#' nested logistic regressions and adjusts p-values separately for each test.
#'
#' @param responses A data frame or matrix of item responses coded 0 and 1.
#' @param group A vector identifying each respondent's group.
#' @param focal The value identifying the focal group.
#' @param match An optional numeric matching-score vector. By default, total
#'   item scores are calculated after excluding incomplete respondents.
#' @param p_adjust_method A method accepted by stats::p.adjust; defaults to
#'   "holm".
#' @param alpha Significance level for adjusted tests; defaults to 0.05.
#' @return A data frame with one row per item. For each test it contains the
#'   likelihood-ratio statistic, degrees of freedom, raw and adjusted p-values,
#'   significance flag, and change in Nagelkerke R-squared. Unestimable
#'   results are missing and produce a warning.
#' @details Uniform DIF compares the score-and-group model with the score-only
#'   model. Non-uniform DIF adds the score-by-group interaction, and overall
#'   DIF compares the interaction model with the score-only model. Respondents
#'   with any missing item response, group, or supplied score are excluded.
#'   The method assumes independent respondents, a suitable matching score and
#'   adequately fitted logistic models.
#' @examples
#' n <- 120
#' responses <- matrix(stats::rbinom(n * 4, 1, 0.5), ncol = 4)
#' colnames(responses) <- paste0("item", 1:4)
#' group <- rep(c("reference", "focal"), each = n / 2)
#' score <- stats::rnorm(n)
#' result <- logistic_dif(responses, group, focal = "focal", match = score)
#' @export
logistic_dif <- function(responses, group, focal, match = NULL,
                         p_adjust_method = "holm", alpha = 0.05) {
  if (!is.matrix(responses) && !is.data.frame(responses))
    stop("responses must be a matrix or data frame of 0/1 items.")
  if (nrow(responses) < 1L || ncol(responses) < 1L)
    stop("responses must contain at least one respondent and one item.")
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, function(x) is.numeric(x) || is.logical(x),
                    logical(1))))
      stop("Every response column must be numeric or logical, coded 0 and 1.")
  } else if (!is.numeric(responses) && !is.logical(responses)) {
    stop("responses must be numeric or logical, coded 0 and 1.")
  }
  responses <- as.matrix(responses)
  if (any(!is.na(responses) & !(responses %in% c(0, 1))))
    stop("Non-missing item responses must be coded 0 or 1.")
  if (!is.atomic(group) || !is.null(dim(group)) || length(group) != nrow(responses))
    stop("group must be a vector with one value per respondent.")
  if (is.numeric(group) && any(!is.na(group) & !is.finite(group)))
    stop("Non-missing group values must be finite.")
  if (length(focal) != 1L || !is.atomic(focal) || is.na(focal))
    stop("focal must be one non-missing group value.")
  if (!is.null(match) &&
      (!is.numeric(match) || !is.null(dim(match)) || length(match) != nrow(responses)))
    stop("match must be a numeric vector with one value per respondent.")
  if (!is.null(match) && any(!is.na(match) & !is.finite(match)))
    stop("Non-missing matching scores must be finite.")
  if (!is.character(p_adjust_method) || length(p_adjust_method) != 1L ||
      is.na(p_adjust_method) || !(p_adjust_method %in% stats::p.adjust.methods))
    stop("p_adjust_method must be a method accepted by stats::p.adjust.")
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop("alpha must be a number strictly between 0 and 1.")

  complete <- stats::complete.cases(responses, group)
  if (!is.null(match)) complete <- complete & !is.na(match)
  excluded <- sum(!complete)
  if (excluded > 0L)
    warning(sprintf("Excluded %d respondent(s) with missing data.", excluded),
            call. = FALSE)
  responses <- responses[complete, , drop = FALSE]
  group <- group[complete]
  if (!is.null(match)) match <- match[complete]
  if (!nrow(responses)) stop("No complete respondents remain.")
  if (length(unique(group)) != 2L || !(focal %in% group))
    stop("Complete respondents must contain exactly two groups, including focal.")
  group <- as.integer(group == focal)
  if (is.null(match)) match <- rowSums(responses)

  items <- colnames(responses)
  if (is.null(items)) items <- rep("", ncol(responses))
  missing_names <- is.na(items) | !nzchar(items)
  items[missing_names] <- paste0("item", which(missing_names))
  result <- data.frame(item = items, n = rep(nrow(responses), ncol(responses)),
                       stringsAsFactors = FALSE, check.names = FALSE)
  tests <- c("uniform", "nonuniform", "overall")
  types <- c("udif", "nudif", "both")
  for (test in tests) {
    result[[paste0(test, "_statistic")]] <- NA_real_
    result[[paste0(test, "_df")]] <- NA_integer_
    result[[paste0(test, "_p_value")]] <- NA_real_
    result[[paste0(test, "_p_adjusted")]] <- NA_real_
    result[[paste0(test, "_significant")]] <- NA
    result[[paste0(test, "_delta_r2")]] <- NA_real_
  }

  problems <- character()
  for (i in seq_len(ncol(responses))) {
    dat <- data.frame(y = responses[, i], score = match, grp = group)
    fits <- list(
      .dif_fit(y ~ score, dat),
      .dif_fit(y ~ score + grp, dat),
      .dif_fit(y ~ score * grp, dat)
    )
    pairs <- list(c(1L, 2L), c(2L, 3L), c(1L, 3L))
    for (j in seq_along(tests)) {
      label <- paste0(items[i], " (", tests[j], ")")
      pair <- pairs[[j]]
      if (!all(vapply(fits[pair], isTRUE, logical(1)))) {
        problems <- c(problems, label)
        next
      }
      had_warning <- FALSE
      value <- tryCatch(
        withCallingHandlers(
          difR::difLogReg(Data = responses[, i, drop = FALSE],
                          group = group, focal.name = 1, match = match,
                          type = types[j], criterion = "LRT", purify = FALSE),
          warning = function(w) {
            had_warning <<- TRUE
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) NULL
      )
      if (is.null(value) || had_warning) {
        problems <- c(problems, label)
        next
      }
      statistic <- value$difStat
      if (!is.numeric(statistic) || length(statistic) != 1L ||
          !is.finite(statistic) || statistic < -1e-7) {
        problems <- c(problems, label)
        next
      }
      statistic <- max(0, statistic)
      df <- if (j == 3L) 2L else 1L
      prefix <- tests[j]
      result[[paste0(prefix, "_statistic")]][i] <- statistic
      result[[paste0(prefix, "_df")]][i] <- df
      result[[paste0(prefix, "_p_value")]][i] <-
        stats::pchisq(statistic, df = df, lower.tail = FALSE)
      delta <- .dif_delta_r2(value$deltaR2, j)
      if (is.na(delta)) {
        problems <- c(problems, paste0(label, ": R-squared change"))
      } else {
        result[[paste0(prefix, "_delta_r2")]][i] <- delta
      }
    }
  }
  for (test in tests) {
    p <- result[[paste0(test, "_p_value")]]
    ok <- !is.na(p)
    if (any(ok)) {
      adjusted <- stats::p.adjust(p[ok], method = p_adjust_method)
      result[[paste0(test, "_p_adjusted")]][ok] <- adjusted
      result[[paste0(test, "_significant")]][ok] <- adjusted < alpha
    }
  }
  if (length(problems))
    warning(paste0("Unestimable or unreliable results: ",
                   paste(unique(problems), collapse = "; "), "."),
            call. = FALSE)
  result
}

#' @noRd
.dif_fit <- function(formula, data) {
  warned <- FALSE
  fit <- tryCatch(
    withCallingHandlers(
      stats::glm(formula, data = data, family = stats::binomial(),
                 control = stats::glm.control(epsilon = 1e-8, maxit = 100)),
      warning = function(w) {
        warned <<- TRUE
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )
  !is.null(fit) && !warned && isTRUE(fit$converged) &&
    !isTRUE(fit$boundary) && fit$rank == length(stats::coef(fit)) &&
    all(is.finite(stats::coef(fit)))
}

#' @noRd
.dif_delta_r2 <- function(x, test_index) {
  if (!is.numeric(x)) return(NA_real_)
  if (length(x) == 1L) {
    answer <- as.numeric(x)
  } else if (is.null(dim(x)) && length(x) == 3L) {
    answer <- x[test_index]
  } else if (is.matrix(x) && nrow(x) == 1L && ncol(x) == 3L) {
    answer <- x[1L, test_index]
  } else if (is.matrix(x) && nrow(x) == 3L && ncol(x) == 1L) {
    answer <- x[test_index, 1L]
  } else {
    return(NA_real_)
  }
  if (length(answer) != 1L || !is.finite(answer)) NA_real_ else as.numeric(answer)
}
