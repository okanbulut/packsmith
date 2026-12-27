#' Simulate Adaptive Test Accuracy
#'
#' Simulate dichotomous adaptive tests using maximum Fisher information item
#' selection and expected a posteriori (EAP) ability estimation.
#'
#' @param item_bank A numeric matrix or data frame with columns a, b, c and d.
#' @param true_ability A numeric vector of true abilities, one per examinee.
#' @param test_length The positive number of distinct items to administer.
#' @return A list containing examinees, administrations, and a one-row summary
#'   data frame. Item IDs are row numbers in the item bank. Bias is the mean
#'   estimated ability minus true ability; RMSE is the root mean squared error.
#'   Both measures exclude non-finite final estimates.
#' @details The simulation uses the 4PL model with logistic scaling constant 1,
#'   a standard normal prior, and EAP numerical integration over -4 to 4 with
#'   33 points. Item selection starts at ability zero. Examinees' responses are
#'   assumed locally independent conditional on ability.
#' @examples
#' bank <- data.frame(a = c(1, 1.2, 0.8), b = c(-1, 0, 1),
#'                    c = c(0, 0, 0), d = c(1, 1, 1))
#' result <- simulate_cat_accuracy(bank, c(-0.5, 0, 0.5), 2)
#' result$summary
#' @export
simulate_cat_accuracy <- function(item_bank, true_ability, test_length) {
  if (!is.matrix(item_bank) && !is.data.frame(item_bank)) {
    stop("item_bank must be a numeric matrix or data frame.")
  }
  required <- c("a", "b", "c", "d")
  bank_names <- colnames(item_bank)
  if (is.null(bank_names) || anyDuplicated(bank_names) ||
      !all(required %in% bank_names)) {
    stop("item_bank must have uniquely named columns a, b, c and d.")
  }
  bank <- item_bank[, required, drop = FALSE]
  if (is.data.frame(bank) && !all(vapply(bank, is.numeric, logical(1)))) {
    stop("The a, b, c and d columns must be numeric.")
  }
  bank <- as.matrix(bank)
  if (!is.numeric(bank) || nrow(bank) == 0L || any(!is.finite(bank))) {
    stop("item_bank must contain at least one item with finite numeric parameters.")
  }
  if (any(bank[, "a"] <= 0) || any(bank[, "c"] < 0) ||
      any(bank[, "d"] > 1) || any(bank[, "c"] >= bank[, "d"])) {
    stop("Require a > 0 and 0 <= c < d <= 1 for every item.")
  }
  if (!is.numeric(true_ability) || !is.null(dim(true_ability)) ||
      any(!is.finite(true_ability))) {
    stop("true_ability must be a vector of finite numeric values.")
  }
  if (!is.numeric(test_length) || length(test_length) != 1L ||
      !is.finite(test_length) || test_length < 1 ||
      test_length != floor(test_length) || test_length > nrow(bank)) {
    stop("test_length must be a positive integer no greater than the bank size.")
  }
  n <- length(true_ability)
  test_length <- as.integer(test_length)
  if (n == 0L) {
    return(list(
      examinees = data.frame(examinee_id = integer(), true_ability = numeric(),
                             estimated_ability = numeric()),
      administrations = data.frame(examinee_id = integer(), position = integer(),
                                   item_id = integer(), response = integer()),
      summary = data.frame(n_total = 0L, n_valid = 0L,
                           bias = NA_real_, rmse = NA_real_)
    ))
  }

  fit <- catR::simulateRespondents(
    thetas = unname(true_ability), itemBank = bank, model = NULL,
    start = list(nrItems = 1, theta = 0, D = 1, randomesque = 1,
                 startSelect = "MFI"),
    test = list(method = "EAP", priorDist = "norm", priorPar = c(0, 1),
                D = 1, parInt = c(-4, 4, 33), itemSelect = "MFI",
                randomesque = 1),
    stop = list(rule = "length", thr = test_length),
    final = list(method = "EAP", priorDist = "norm", priorPar = c(0, 1),
                 D = 1, parInt = c(-4, 4, 33)),
    save.output = FALSE
  )
  estimates <- as.numeric(fit$estimatedThetas)
  if (length(estimates) != n) {
    stop("catR returned an unexpected number of final estimates.")
  }
  items <- cat_accuracy_columns(fit$responses.df, c("item", "items", "itemid"),
                                n, test_length)
  responses <- cat_accuracy_columns(fit$responses.df,
                                    c("response", "responses", "resp"),
                                    n, test_length)
  if (any(!is.finite(items)) || any(items != floor(items)) ||
      any(items < 1 | items > nrow(bank)) ||
      any(!is.finite(responses)) || any(!responses %in% c(0, 1)) ||
      any(vapply(seq_len(n), function(i) anyDuplicated(items[i, ]) > 0L,
                 logical(1)))) {
    stop("catR returned invalid item administrations or responses.")
  }

  valid <- is.finite(estimates)
  errors <- estimates[valid] - true_ability[valid]
  list(
    examinees = data.frame(examinee_id = seq_len(n),
                           true_ability = unname(true_ability),
                           estimated_ability = estimates),
    administrations = data.frame(
      examinee_id = rep(seq_len(n), each = test_length),
      position = rep(seq_len(test_length), times = n),
      item_id = as.integer(as.vector(t(items))),
      response = as.integer(as.vector(t(responses)))
    ),
    summary = data.frame(n_total = n, n_valid = sum(valid),
                         bias = if (any(valid)) mean(errors) else NA_real_,
                         rmse = if (any(valid)) sqrt(mean(errors^2)) else NA_real_)
  )
}

#' @noRd
cat_accuracy_columns <- function(x, prefixes, n, test_length) {
  if (!is.data.frame(x) || nrow(x) != n || is.null(names(x))) {
    stop("catR returned an unexpected responses.df structure.")
  }
  names_clean <- gsub("[^a-z0-9]", "", tolower(names(x)))
  pattern <- paste0("^(?:", paste(prefixes, collapse = "|"), ")([0-9]+)$")
  matches <- regexec(pattern, names_clean, perl = TRUE)
  parts <- regmatches(names_clean, matches)
  indices <- which(lengths(parts) == 2L)
  positions <- vapply(parts[indices], function(z) as.integer(z[2L]), integer(1))
  if (length(indices) != test_length || anyDuplicated(positions) ||
      !setequal(positions, seq_len(test_length))) {
    stop("Cannot identify the item or response columns in catR's responses.df.")
  }
  selected <- x[, indices[order(positions)], drop = FALSE]
  if (!all(vapply(selected, is.numeric, logical(1)))) {
    stop("catR returned non-numeric item or response columns.")
  }
  as.matrix(selected)
}
