#' Check local dependence with Yen's Q3
#'
#' Fit a dichotomous Rasch model and flag item pairs with residual
#' correlations strictly above a chosen cutoff.
#'
#' @param responses A numeric matrix or data frame of dichotomous responses,
#'   with people in rows and items in columns.
#' @param cutoff A single finite numeric cutoff for the unadjusted Q3 correlation.
#' @return A list containing a named item-by-item Q3 matrix and a data frame
#'   of distinct item pairs with columns item1, item2, q3, and flagged.
#' @details People with any missing response are removed before fitting. The
#'   Rasch model assumes a single latent trait. Q3 values are taken from the
#'   table returned by easyRasch2, at the precision it supplies.
#' @examples
#' responses <- matrix(sample(0:1, 600, replace = TRUE), ncol = 5)
#' colnames(responses) <- paste0("Item", seq_len(ncol(responses)))
#' result <- check_q3(responses, cutoff = 0.2)
#' result$pairs
#' @export
check_q3 <- function(responses, cutoff) {
  if (!is.numeric(cutoff) || is.complex(cutoff) || length(cutoff) != 1L ||
      is.na(cutoff) || !is.finite(cutoff)) {
    stop("cutoff must be one finite numeric value.", call. = FALSE)
  }
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.", call. = FALSE)
  }
  if (is.data.frame(responses)) {
    numeric_columns <- vapply(responses, function(x) {
      is.numeric(x) && !is.complex(x)
    }, logical(1))
    if (!all(numeric_columns)) {
      stop("All response columns must be numeric, not factors or text.",
           call. = FALSE)
    }
  } else if (!is.numeric(responses) || is.complex(responses)) {
    stop("responses must contain numeric values.", call. = FALSE)
  }

  responses <- as.matrix(responses)
  if (ncol(responses) < 2L) {
    stop("Provide responses for at least two items.", call. = FALSE)
  }
  observed <- responses[!is.na(responses)]
  if (any(!is.finite(observed)) || any(!observed %in% c(0, 1))) {
    stop("Observed responses must be coded 0 or 1.", call. = FALSE)
  }

  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- rep("", ncol(responses))
  missing_names <- is.na(item_names) | !nzchar(trimws(item_names))
  item_names[missing_names] <- paste0("Item", which(missing_names))
  item_names <- make.unique(item_names)
  colnames(responses) <- item_names

  responses <- responses[stats::complete.cases(responses), , drop = FALSE]
  if (nrow(responses) < 3L) {
    stop("At least three people with complete responses are required.",
         call. = FALSE)
  }
  if (any(colSums(responses) == 0L | colSums(responses) == nrow(responses))) {
    stop("Each item must have both 0 and 1 among complete responses.",
         call. = FALSE)
  }

  table <- tryCatch(
    easyRasch2::RMlocdepQ3(responses, cutoff = NULL, output = "dataframe",
                           estimator = "CML"),
    error = function(e) {
      stop("The Rasch model or Q3 calculation failed: ", conditionMessage(e),
           ". Check that the complete responses support a Rasch model.",
           call. = FALSE)
    }
  )
  q3 <- q3_table_matrix(table, item_names)
  index <- which(lower.tri(q3), arr.ind = TRUE)
  values <- q3[index]
  pairs <- data.frame(
    item1 = item_names[index[, 2L]],
    item2 = item_names[index[, 1L]],
    q3 = values,
    flagged = values > cutoff,
    stringsAsFactors = FALSE
  )
  list(q3 = q3, pairs = pairs)
}

#' @noRd
q3_table_matrix <- function(table, item_names) {
  n <- length(item_names)
  if (!is.data.frame(table) && !is.matrix(table)) {
    stop("The Q3 calculation returned an unexpected table format.", call. = FALSE)
  }
  table <- as.data.frame(table, stringsAsFactors = FALSE, check.names = FALSE)
  row_labels <- rownames(table)
  if (ncol(table) == n + 1L) {
    row_labels <- as.character(table[[1L]])
    table <- table[, -1L, drop = FALSE]
  }
  if (nrow(table) != n || ncol(table) != n) {
    stop("The Q3 calculation returned an unexpected table size.", call. = FALSE)
  }
  if (length(row_labels) == n && !anyDuplicated(row_labels) &&
      setequal(row_labels, item_names)) {
    table <- table[match(item_names, row_labels), , drop = FALSE]
  }
  if (!anyDuplicated(names(table)) && setequal(names(table), item_names)) {
    table <- table[, match(item_names, names(table)), drop = FALSE]
  }

  cells <- lapply(table, function(x) {
    suppressWarnings(as.numeric(as.character(x)))
  })
  cells <- matrix(unlist(cells, use.names = FALSE), nrow = n, ncol = n)
  q3 <- matrix(NA_real_, nrow = n, ncol = n,
               dimnames = list(item_names, item_names))
  diag(q3) <- 1
  for (i in seq_len(n - 1L)) {
    for (j in seq.int(i + 1L, n)) {
      value <- cells[j, i]
      if (!is.finite(value)) value <- cells[i, j]
      if (!is.finite(value) || abs(value) > 1) {
        stop("A Q3 correlation could not be calculated for items ",
             item_names[i], " and ", item_names[j],
             ". Check that the complete responses support the model.",
             call. = FALSE)
      }
      q3[i, j] <- q3[j, i] <- value
    }
  }
  q3
}
