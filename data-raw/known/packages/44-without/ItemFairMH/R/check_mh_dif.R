#' Mantel-Haenszel item fairness check
#'
#' Tests dichotomous items for differential item functioning using the
#' Mantel-Haenszel method and reports ETS effect-size categories.
#'
#' @param responses Numeric matrix or data frame with respondents in rows and
#'   items in columns, coded 0 or 1.
#' @param group Vector identifying the two groups, with one value per respondent.
#' @param focal Value in group identifying the focal group.
#' @param alpha Significance level for flagging DIF, strictly between 0 and 1.
#' @return A data frame with one row per item and columns item, mh_chisq,
#'   p_value, flagged, common_odds_ratio, delta_mh, and ets_category.
#'   Unestimable results are missing.
#' @details Respondents missing any response or group value are removed before
#'   total scores are calculated. The method assumes independent respondents,
#'   comparable respondents within total-score strata, and a common group odds
#'   ratio across strata. DIF is evidence to investigate, not proof of
#'   unfairness. P-values and flags are not adjusted for multiple testing.
#'   ETS categories use a 0.05 significance level independently of alpha.
#' @examples
#' x <- matrix(sample(0:1, 240, replace = TRUE), ncol = 4)
#' colnames(x) <- paste0('Item', 1:4)
#' g <- rep(c('reference', 'focal'), each = 30)
#' check_mh_dif(x, g, focal = 'focal')
#' @export
check_mh_dif <- function(responses, group, focal, alpha = 0.05) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop('responses must be a numeric matrix or data frame.')
  }
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop('Every response column must be numeric and coded 0 or 1.')
    }
    responses <- as.matrix(responses)
  }
  if (!is.numeric(responses) || nrow(responses) == 0L || ncol(responses) == 0L) {
    stop('responses must be a nonempty numeric matrix with at least one item.')
  }
  if (any(!is.na(responses) & !(responses %in% c(0, 1)))) {
    stop('All nonmissing responses must be coded 0 or 1.')
  }
  if ((!is.atomic(group) && !is.factor(group)) || !is.null(dim(group)) ||
      length(group) != nrow(responses)) {
    stop('group must be a vector with one value per respondent.')
  }
  if (length(focal) != 1L || is.na(focal) || !is.atomic(focal)) {
    stop('focal must be one nonmissing group value.')
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop('alpha must be a number strictly between 0 and 1.')
  }

  keep <- stats::complete.cases(responses) & !is.na(group)
  removed <- sum(!keep)
  if (removed > 0L) {
    warning(sprintf('Removed %d respondent(s) with missing responses or group.',
                    removed), call. = FALSE)
  }
  responses <- responses[keep, , drop = FALSE]
  group <- as.character(group[keep])
  focal <- as.character(focal)
  groups <- unique(group)
  if (length(groups) != 2L || !(focal %in% groups)) {
    stop('Exactly two groups must remain, including the focal group.')
  }

  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- paste0('Item', seq_len(ncol(responses)))
  blank <- is.na(item_names) | !nzchar(item_names)
  item_names[blank] <- paste0('Item', which(blank))
  colnames(responses) <- paste0('Item', seq_len(ncol(responses)))
  group_code <- as.integer(group == focal)

  fit <- difR::difMH(Data = responses, group = group_code, focal.name = 1,
                     match = 'score', MHstat = 'MHChisq', correct = TRUE,
                     exact = FALSE, alpha = alpha, purify = FALSE,
                     p.adjust.method = NULL, save.output = FALSE)
  n_items <- ncol(responses)
  fields <- c('MH', 'p.value', 'alphaMH', 'varLambda')
  for (field in fields) {
    if (is.null(fit[[field]]) || length(fit[[field]]) != n_items) {
      stop(sprintf('difR::difMH did not return the expected %s values.', field))
    }
  }
  chisq <- as.numeric(fit[['MH']])
  p <- as.numeric(fit[['p.value']])
  odds <- as.numeric(fit[['alphaMH']])
  variance <- as.numeric(fit[['varLambda']])
  chisq[!is.finite(chisq)] <- NA_real_
  p[!is.finite(p)] <- NA_real_
  odds[!is.finite(odds) | odds <= 0] <- NA_real_
  variance[!is.finite(variance) | variance < 0] <- NA_real_
  delta <- -2.35 * log(odds)

  category <- rep(NA_character_, n_items)
  valid <- !is.na(delta) & !is.na(p)
  category[valid & (abs(delta) < 1 | p >= 0.05)] <- 'A'
  remaining <- valid & is.na(category)
  category[remaining] <- 'B'
  se <- 2.35 * sqrt(variance)
  large <- remaining & abs(delta) >= 1.5 & !is.na(se) &
    (abs(delta) - 1 > stats::qnorm(0.95) * se)
  category[large] <- 'C'
  category[remaining & abs(delta) >= 1.5 & is.na(se)] <- NA_character_

  data.frame(item = item_names, mh_chisq = chisq, p_value = p,
             flagged = p < alpha, common_odds_ratio = odds,
             delta_mh = delta, ets_category = category,
             stringsAsFactors = FALSE, row.names = NULL)
}
