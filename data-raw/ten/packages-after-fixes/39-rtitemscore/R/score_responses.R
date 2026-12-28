#' Score Responses by Accuracy and Response Time
#'
#' Calculate a rate-correct score for each item response by dividing accuracy
#' by response time.
#'
#' @param accuracy A numeric matrix or data frame with people in rows and items
#'   in columns. Values must be 0, 1, or missing.
#' @param response_time A numeric matrix or data frame of positive, finite
#'   response times, in the same units and aligned with accuracy. Missing values
#'   are allowed.
#' @return A numeric matrix with the dimensions and dimnames of accuracy.
#'   Scores are missing wherever accuracy or response time is missing.
#' @examples
#' accuracy <- rbind(c(1, 0), c(1, 1))
#' response_time <- rbind(c(2, 3), c(4, 2))
#' score_responses(accuracy, response_time)
#' accuracy[1, 1] <- NA
#' response_time[2, 2] <- NA
#' score_responses(accuracy, response_time)
#' @export
score_responses <- function(accuracy, response_time) {
  check_input <- function(x, name) {
    if (is.data.frame(x)) {
      if (!all(vapply(x, function(column) {
        is.numeric(column) && !is.complex(column)
      }, logical(1)))) {
        stop(name, " must contain only numeric columns.", call. = FALSE)
      }
      x <- as.matrix(x)
    }
    if (!is.matrix(x) || !is.numeric(x) || is.complex(x)) {
      stop(name, " must be a numeric matrix or data frame.", call. = FALSE)
    }
    x
  }

  accuracy <- check_input(accuracy, "accuracy")
  response_time <- check_input(response_time, "response_time")

  if (!identical(dim(accuracy), dim(response_time))) {
    stop("accuracy and response_time must have the same dimensions.", call. = FALSE)
  }
  if (any(!is.na(accuracy) & accuracy != 0 & accuracy != 1)) {
    stop("Nonmissing accuracy values must be 0 or 1.", call. = FALSE)
  }
  if (any(is.nan(response_time) |
          (!is.na(response_time) &
           (!is.finite(response_time) | response_time <= 0)))) {
    stop("Nonmissing response times must be positive and finite.", call. = FALSE)
  }

  scores <- accuracy / response_time
  scores[is.na(accuracy) | is.na(response_time)] <- NA_real_
  dimnames(scores) <- dimnames(accuracy)
  scores
}
