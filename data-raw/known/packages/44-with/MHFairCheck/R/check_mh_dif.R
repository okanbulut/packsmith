#' Screen items for Mantel-Haenszel DIF
#'
#' Screens dichotomous items for uniform differential item functioning (DIF)
#' using the continuity-corrected Mantel-Haenszel test.
#'
#' @param responses A data frame or matrix of 0/1 item responses, with one
#'   person per row and one item per column.
#' @param group A vector identifying each person's group, with exactly two
#'   observed values.
#' @param focal The value identifying the focal group.
#' @return A list containing results, a data frame with item, odds_ratio, delta,
#'   chi_square, p_value, significant, and ets_class columns, and n_excluded,
#'   the number of rows removed for missing responses or group membership.
#'   Unestimable statistics and classifications are missing.
#' @details Matching uses the total score including the studied item. An odds
#'   ratio above one and a negative delta indicate that the item is harder for
#'   the focal group. Significance uses an unadjusted 0.05 threshold. ETS
#'   categories incorporate effect magnitude and uncertainty: A denotes
#'   negligible, B moderate, and C large DIF. The method assumes total scores
#'   provide meaningful matching and enough observations in informative strata
#'   for the chi-square approximation. Strata with no information are omitted.
#'   Opposing effects at different ability levels can cancel, and DIF alone
#'   does not establish unfairness.
#' @examples
#' responses <- matrix(sample(0:1, 240, replace = TRUE), ncol = 4)
#' group <- rep(c("reference", "focal"), each = 30)
#' result <- check_mh_dif(responses, group, "focal")
#' result$results
#' @export
check_mh_dif <- function(responses, group, focal) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.")
  }
  if (ncol(responses) < 1L) stop("responses must contain at least one item.")
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      is.numeric(x) || is.logical(x)
    }, logical(1))
    if (!all(valid_columns)) stop("Each response column must be numeric or logical and coded 0/1.")
  } else if (!is.numeric(responses) && !is.logical(responses)) {
    stop("responses must be numeric or logical and coded 0/1.")
  }
  x <- as.matrix(responses)
  if (any(!is.na(x) & !(x %in% c(0, 1)))) {
    stop("Non-missing responses must be coded 0 or 1.")
  }
  if (!is.atomic(group) || !is.null(dim(group)) || length(group) != nrow(x)) {
    stop("group must be a vector with one value per response row.")
  }
  if (!is.atomic(focal) || length(focal) != 1L || is.na(focal)) {
    stop("focal must be a single non-missing group value.")
  }
  group_text <- as.character(group)
  focal_text <- as.character(focal)
  observed <- unique(group_text[!is.na(group_text)])
  if (length(observed) != 2L) stop("group must have exactly two observed values.")
  if (!(focal_text %in% observed)) stop("focal must identify one of the observed groups.")

  item_names <- colnames(x)
  if (is.null(item_names)) item_names <- paste0("Item", seq_len(ncol(x)))
  keep <- stats::complete.cases(x, group)
  n_excluded <- as.integer(sum(!keep))
  x <- x[keep, , drop = FALSE]
  g <- group_text[keep]
  n_items <- ncol(x)
  results <- data.frame(
    item = item_names, odds_ratio = rep(NA_real_, n_items),
    delta = rep(NA_real_, n_items), chi_square = rep(NA_real_, n_items),
    p_value = rep(NA_real_, n_items), significant = rep(NA, n_items),
    ets_class = rep(NA_character_, n_items), stringsAsFactors = FALSE
  )
  if (length(unique(g)) < 2L) {
    return(list(results = results, n_excluded = n_excluded))
  }

  score <- rowSums(x)
  informative <- vapply(seq_len(n_items), function(j) {
    any(vapply(split(seq_along(score), score), function(rows) {
      length(rows) > 1L && length(unique(g[rows])) == 2L &&
        length(unique(x[rows, j])) == 2L
    }, logical(1)))
  }, logical(1))
  indices <- which(informative)
  if (!length(indices)) return(list(results = results, n_excluded = n_excluded))

  # Supply the original total explicitly when excluding uninformative items.
  data_mh <- x[, indices, drop = FALSE]
  storage.mode(data_mh) <- "numeric"
  colnames(data_mh) <- paste0("item_", seq_along(indices))
  fit <- difR::difMH(Data = data_mh, group = g, focal.name = focal_text,
                     match = score, MHstat = "MHChisq", correct = TRUE,
                     exact = FALSE, alpha = 0.05, purify = FALSE,
                     p.adjust.method = NULL)
  needed <- c("MH", "p.value", "alphaMH", "varLambda")
  if (!all(needed %in% names(fit))) {
    stop("difR::difMH did not return the expected MH, p.value, alphaMH, and varLambda components.")
  }
  if (any(vapply(fit[needed], length, integer(1)) != length(indices))) {
    stop("difR::difMH returned statistics with unexpected lengths.")
  }
  odds <- as.numeric(fit$alphaMH)
  odds[is.nan(odds) | odds < 0] <- NA_real_
  delta <- -2.35 * log(odds)
  chi <- as.numeric(fit$MH)
  p <- as.numeric(fit$p.value)
  chi[!is.finite(chi)] <- NA_real_
  p[!is.finite(p)] <- NA_real_
  variance <- as.numeric(fit$varLambda)
  se <- 2.35 * sqrt(pmax(variance, 0))
  se[!is.finite(variance) | variance < 0] <- NA_real_

  ets <- rep(NA_character_, length(indices))
  estimable <- is.finite(delta) & is.finite(se)
  magnitude <- abs(delta[estimable])
  uncertainty <- se[estimable]
  category <- rep("B", length(magnitude))
  category[magnitude < 1 | magnitude <= stats::qnorm(0.975) * uncertainty] <- "A"
  category[magnitude >= 1.5 & magnitude - stats::qnorm(0.95) * uncertainty > 1] <- "C"
  ets[estimable] <- category

  results$odds_ratio[indices] <- odds
  results$delta[indices] <- delta
  results$chi_square[indices] <- chi
  results$p_value[indices] <- p
  results$significant[indices] <- p < 0.05
  results$ets_class[indices] <- ets
  list(results = results, n_excluded = n_excluded)
}
