#' Fit a graded response model
#'
#' Fits Samejima's logistic graded response model with a standard normal trait,
#' locally independent items, positive discriminations, and no scaling multiplier.
#' Unobserved categories are dropped before fitting.
#' @param responses A data frame or matrix of integer responses or ordered factors,
#'   with people in rows and items in columns.
#' @param categories An optional named list giving the ordered category codes for
#'   every item. When omitted, ordered-factor levels or the integer range of each
#'   numeric item are used.
#' @return A list containing item_parameters, category_map, and convergence.
#'   The mapping includes dropped categories with missing fitted category numbers.
#' @details Partially answered rows are retained and completely empty rows are
#'   removed. The optimizer uses at most 1000 quasi-Newton iterations and its
#'   default convergence tolerance. A warning reports non-convergence. End
#'   categories can be identified as unobserved only if they are declared in
#'   categories or in ordered-factor levels.
#' @examples
#' x <- data.frame(item1 = sample(1:3, 100, TRUE),
#'                 item2 = sample(1:3, 100, TRUE),
#'                 item3 = sample(1:3, 100, TRUE))
#' # A real analysis requires items measuring a common trait.
#' @export
fit_graded_response <- function(responses, categories = NULL) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix.")
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain at least one row and one item.")
  }
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- paste0("item", seq_len(ncol(responses)))
  if (anyNA(item_names) || any(!nzchar(item_names)) || anyDuplicated(item_names)) {
    stop("Item column names must be nonempty and unique.")
  }
  colnames(responses) <- item_names
  if (!is.null(categories)) {
    if (!is.list(categories) || is.null(names(categories)) ||
        anyNA(names(categories)) || anyDuplicated(names(categories)) ||
        length(categories) != length(item_names) ||
        !setequal(names(categories), item_names)) {
      stop("categories must be a named list with exactly one entry per item.")
    }
  }

  mapped <- vector("list", length(item_names))
  maps <- vector("list", length(item_names))
  dropped <- character()
  for (i in seq_along(item_names)) {
    item <- item_names[i]
    x <- responses[, i]
    if (is.ordered(x)) {
      values <- as.character(x)
      codes <- if (is.null(categories)) levels(x) else categories[[item]]
      if (!is.atomic(codes) || is.list(codes) || is.null(codes)) {
        stop("Categories for ", item, " must be a vector of ordered-factor labels.")
      }
      codes <- as.character(codes)
      if (anyNA(codes) || anyDuplicated(codes) ||
          any(!codes %in% levels(x))) {
        stop("Categories for ", item, " must be distinct ordered-factor levels.")
      }
      if (is.unsorted(match(codes, levels(x)), strictly = TRUE)) {
        stop("Categories for ", item, " must follow the ordered-factor level order.")
      }
    } else if (is.numeric(x) && !is.factor(x)) {
      if (any(!is.finite(x[!is.na(x)])) ||
          any(x[!is.na(x)] != trunc(x[!is.na(x)]))) {
        stop("Responses for ", item, " must be finite integer codes or NA.")
      }
      values <- x
      if (is.null(categories)) {
        observed_values <- x[!is.na(x)]
        if (!length(observed_values)) stop("Item ", item, " has no observed responses.")
        codes <- seq(min(observed_values), max(observed_values), by = 1)
      } else {
        codes <- categories[[item]]
        if (!is.numeric(codes) || anyNA(codes) || any(!is.finite(codes)) ||
            any(codes != trunc(codes)) || anyDuplicated(codes)) {
          stop("Categories for ", item, " must be distinct finite integer codes.")
        }
      }
    } else {
      stop("Item ", item, " must contain integer codes or be an ordered factor.")
    }
    if (!length(codes)) stop("Provide at least two categories for ", item, ".")
    positions <- match(values, codes)
    if (any(!is.na(values) & is.na(positions))) {
      stop("Some responses for ", item, " are not in its supplied categories.")
    }
    observed <- tabulate(positions[!is.na(positions)], nbins = length(codes)) > 0L
    if (sum(observed) < 2L) {
      stop("Item ", item, " has fewer than two observed categories.")
    }
    fitted <- rep(NA_integer_, length(codes))
    fitted[observed] <- seq_len(sum(observed))
    mapped[[i]] <- fitted[positions]
    maps[[i]] <- data.frame(item = rep(item, length(codes)),
                            original_category = codes,
                            fitted_category = fitted, observed = observed,
                            stringsAsFactors = FALSE)
    if (any(!observed)) {
      dropped <- c(dropped, paste0(item, ": ",
                                   paste(as.character(codes[!observed]), collapse = ", ")))
    }
  }
  if (length(dropped)) {
    warning("Dropped unobserved categories (threshold meanings change): ",
            paste(dropped, collapse = "; "), call. = FALSE)
  }
  data <- as.data.frame(mapped, optional = TRUE)
  names(data) <- item_names
  rownames(data) <- rownames(responses)
  data <- data[rowSums(!is.na(data)) > 0L, , drop = FALSE]
  category_map <- do.call(rbind, maps)
  rownames(category_map) <- NULL

  model <- ltm::grm(data, constrained = FALSE, IRT.param = TRUE,
                    na.action = NULL, control = list(iter.qN = 1000))
  if (is.null(model$convergence) || length(model$convergence) != 1L ||
      is.na(model$convergence)) {
    stop("The fitted model did not report an optimizer convergence code.")
  }
  if (model$convergence != 0L) {
    warning("The graded response optimizer did not converge (code ",
            model$convergence, "); inspect the estimates.", call. = FALSE)
  }
  estimates <- stats::coef(model)
  parameters <- vector("list", length(item_names))
  for (i in seq_along(item_names)) {
    item <- item_names[i]
    if (is.matrix(estimates) || is.data.frame(estimates)) {
      if (is.null(rownames(estimates)) || !item %in% rownames(estimates)) {
        stop("The fitted coefficients do not contain item ", item, ".")
      }
      co <- unlist(estimates[item, , drop = FALSE], use.names = TRUE)
      names(co) <- colnames(estimates)
    } else if (is.list(estimates) && !is.null(names(estimates)) &&
               item %in% names(estimates)) {
      co <- estimates[[item]]
    } else {
      stop("The fitted coefficients have an unexpected structure.")
    }
    if (is.null(names(co)) || !"Dscrmn" %in% names(co)) {
      stop("The fitted coefficients for ", item, " lack a named discrimination.")
    }
    threshold_names <- grep("^Extrmt[0-9]+$", names(co), value = TRUE)
    threshold_names <- threshold_names[order(as.integer(sub("^Extrmt", "", threshold_names)))]
    thresholds <- unname(co[threshold_names])
    thresholds <- thresholds[!is.na(thresholds)]
    discrimination <- unname(co["Dscrmn"])
    k <- sum(category_map$item == item & category_map$observed)
    if (length(thresholds) != k - 1L || any(!is.finite(thresholds)) ||
        length(discrimination) != 1L || !is.finite(discrimination)) {
      stop("The fitted coefficients for ", item, " are missing or invalid.")
    }
    parameters[[i]] <- data.frame(item = item, category = seq_len(k),
                                  threshold = c(NA_real_, thresholds),
                                  discrimination = discrimination,
                                  stringsAsFactors = FALSE)
  }
  item_parameters <- do.call(rbind, parameters)
  rownames(item_parameters) <- NULL
  slopes <- vapply(parameters, function(x) x$discrimination[1L], numeric(1))
  if (all(slopes < 0)) {
    item_parameters$discrimination <- -item_parameters$discrimination
    item_parameters$threshold <- -item_parameters$threshold
  }
  for (item in item_names) {
    p <- item_parameters[item_parameters$item == item, , drop = FALSE]
    if (p$discrimination[1L] <= 0 ||
        is.unsorted(p$threshold[-1L], strictly = TRUE)) {
      stop("The fit for ", item, " does not have positive discrimination and increasing thresholds; check item direction and model fit.")
    }
  }
  list(item_parameters = item_parameters, category_map = category_map,
       convergence = list(code = model$convergence,
                          description = if (model$convergence == 0L) "Converged" else "Did not converge"))
}
