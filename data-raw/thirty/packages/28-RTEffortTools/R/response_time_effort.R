#' Response Time Effort
#'
#' Flag responses below 10 percent of their item's mean response time and
#' calculate each student's proportion of observed responses not flagged.
#' Unusually short response times are treated as indicators of rapid guessing.
#'
#' @param times Numeric matrix or data frame of nonnegative response times,
#'   with students in rows and items in columns. All times must use the same
#'   unit. Missing values are allowed.
#' @return A list with item_mean and threshold, numeric vectors named by item;
#'   rapid_guess, a logical matrix retaining missing values; and effort, a
#'   numeric vector named by student when row names are available. Items and
#'   students without observed times have missing means and effort, respectively.
#' @examples
#' times <- rbind(student1 = c(item1 = 0.5, item2 = 10),
#'                student2 = c(item1 = 19.5, item2 = 10))
#' response_time_effort(times)
#' @export
response_time_effort <- function(times) {
  if (is.data.frame(times)) {
    if (!all(vapply(times, is.numeric, logical(1)))) {
      stop("Every column of times must be numeric.")
    }
    times <- as.matrix(times)
  } else if (!is.matrix(times) || !is.numeric(times)) {
    stop("times must be a numeric matrix or data frame.")
  }

  if (any(!is.finite(times) & !is.na(times))) {
    stop("Response times must be finite or missing.")
  }
  if (any(times < 0, na.rm = TRUE)) {
    stop("Response times must be nonnegative.")
  }

  if (is.null(colnames(times)) && ncol(times) > 0L) {
    colnames(times) <- paste0("item", seq_len(ncol(times)))
  }

  item_mean <- base::colMeans(times, na.rm = TRUE)
  item_mean[is.nan(item_mean)] <- NA_real_
  threshold <- 0.1 * item_mean
  rapid_guess <- sweep(times, 2L, threshold, FUN = "<")
  effort <- base::rowMeans(!rapid_guess, na.rm = TRUE)
  effort[is.nan(effort)] <- NA_real_

  list(item_mean = item_mean, threshold = threshold,
       rapid_guess = rapid_guess, effort = effort)
}
