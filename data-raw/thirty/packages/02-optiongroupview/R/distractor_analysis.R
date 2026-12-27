#' Option Proportions by Score Group
#'
#' Calculate distractor proportions and draw a separate plot for each item.
#'
#' @param responses A data frame or matrix with one student per row and one item per column.
#' @param key A character vector of correct options in item order. Required when scores is NULL.
#' @param scores A numeric vector of total scores, or NULL to calculate scores from the key.
#' @param n_groups The requested positive integer number of score groups.
#' @return Invisibly, a list containing the data frames proportions and groups. The proportions data frame has columns item, group, option, count, n_answered, and proportion. The groups data frame has columns group, n_students, min_score, and max_score.
#' @details Tied scores remain together. Groups are formed from the midpoint ranks of tied scores and are numbered in increasing score order; empty groups are omitted. When scores are calculated, students with any missing response are excluded. With supplied scores, students with missing scores are excluded and missing responses are excluded from the corresponding item denominators. If an item has no observed options, its option is reported as missing. Proportions are missing for item-groups with no observed responses.
#' @examples
#' responses <- data.frame(item1 = c("A", "B", "A", "B"),
#'                         item2 = c("C", "C", "D", "C"))
#' result <- distractor_analysis(responses, key = c("A", "C"), n_groups = 2)
#' result$proportions
#' @export
distractor_analysis <- function(responses, key = NULL, scores = NULL, n_groups = 3) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix.")
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain at least one student and one item.")
  }
  if (length(n_groups) != 1L || !is.numeric(n_groups) ||
      is.na(n_groups) || !is.finite(n_groups) ||
      n_groups < 1 || n_groups != floor(n_groups)) {
    stop("n_groups must be a positive integer.")
  }
  n_items <- ncol(responses)
  n_students <- nrow(responses)
  if (!is.null(key) && (!is.character(key) || length(key) != n_items ||
                        anyNA(key) || !is.null(dim(key)))) {
    stop("key must be a character vector with one nonmissing option per item.")
  }
  if (is.null(scores) && is.null(key)) {
    stop("Supply key when scores is NULL.")
  }
  if (!is.null(scores) && (!is.numeric(scores) || !is.null(dim(scores)) ||
                            length(scores) != n_students ||
                            any(!is.finite(scores) & !is.na(scores)))) {
    stop("scores must be a numeric vector with one finite or missing value per student.")
  }
  data <- as.data.frame(responses, stringsAsFactors = FALSE)
  valid_column <- vapply(data, function(x) {
    is.atomic(x) && is.null(dim(x))
  }, logical(1))
  if (!all(valid_column)) {
    stop("Each response column must be an atomic vector of options.")
  }
  item_names <- names(data)
  if (is.null(item_names)) item_names <- rep("", n_items)
  missing_names <- is.na(item_names) | !nzchar(item_names)
  item_names[missing_names] <- paste0("Item ", which(missing_names))
  item_names <- make.unique(item_names)
  data <- lapply(data, as.character)

  if (is.null(scores)) {
    keep <- Reduce(`&`, lapply(data, function(x) !is.na(x)))
  } else {
    keep <- !is.na(scores)
  }
  if (!any(keep)) stop("No students remain after excluding missing scores or responses.")
  data <- lapply(data, function(x) x[keep])
  if (is.null(scores)) {
    correct <- vapply(seq_len(n_items), function(i) data[[i]] == key[i],
                      logical(sum(keep)))
    scores <- rowSums(correct)
  } else {
    scores <- scores[keep]
  }

  runs <- rle(sort(scores))
  midpoints <- cumsum(runs$lengths) - (runs$lengths - 1) / 2
  target <- min(n_groups, length(runs$values))
  bins <- floor((midpoints - 1) * target / length(scores)) + 1
  bins <- match(bins, unique(bins))
  group <- bins[match(scores, runs$values)]
  n_actual <- max(group)
  groups <- data.frame(
    group = seq_len(n_actual),
    n_students = tabulate(group, nbins = n_actual),
    min_score = vapply(seq_len(n_actual), function(g) min(scores[group == g]), numeric(1)),
    max_score = vapply(seq_len(n_actual), function(g) max(scores[group == g]), numeric(1))
  )

  parts <- lapply(seq_len(n_items), function(i) {
    observed <- !is.na(data[[i]])
    options <- sort(unique(data[[i]][observed]))
    no_options <- length(options) == 0L
    levels_option <- if (no_options) "(no observed option)" else options
    input <- data.frame(
      group = factor(group[observed], levels = seq_len(n_actual)),
      option = factor(data[[i]][observed], levels = levels_option)
    )
    counts <- stats::xtabs(~ group + option, data = input,
                           drop.unused.levels = FALSE)
    denominators <- rowSums(counts)
    proportions <- counts
    proportions[] <- NA_real_
    answered <- denominators > 0L
    proportions[answered, ] <- counts[answered, , drop = FALSE] / denominators[answered]

    colours <- grDevices::rainbow(length(levels_option))
    graphics::matplot(seq_len(n_actual), proportions, type = "b",
                      xlim = c(0.5, n_actual + 0.5), ylim = c(0, 1),
                      xaxt = "n", xlab = "Score group", ylab = "Proportion",
                      main = item_names[i], col = colours,
                      pch = rep(seq_len(25L), length.out = length(levels_option)),
                      lty = 1)
    graphics::axis(1, at = seq_len(n_actual), labels = seq_len(n_actual))
    if (!no_options) {
      graphics::legend("topright", legend = options, col = colours,
                       pch = rep(seq_len(25L), length.out = length(options)),
                       lty = 1, title = "Option")
    }
    grid <- expand.grid(group = seq_len(n_actual), option_index = seq_along(levels_option))
    data.frame(item = item_names[i], group = grid$group,
               option = if (no_options) NA_character_ else options[grid$option_index],
               count = as.vector(counts), n_answered = denominators[grid$group],
               proportion = as.vector(proportions), stringsAsFactors = FALSE)
  })
  result <- do.call(rbind, parts)
  rownames(result) <- NULL
  invisible(list(proportions = result, groups = groups))
}
