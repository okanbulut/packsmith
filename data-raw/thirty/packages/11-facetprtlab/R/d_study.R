#' Project a persons-by-raters-by-tasks D-study
#'
#' Projects generalizability and dependability for crossed random facets using
#' unchanged G-study variance components and one score per cell.
#'
#' @param g_study List returned by g_study.
#' @param n_raters Vector of positive integer numbers of raters.
#' @param n_tasks Vector of positive integer numbers of tasks.
#' @return A data frame with one row per combination of facet counts and the
#'   universe variance, relative and absolute error variances, generalizability,
#'   and dependability. Coefficients with zero denominators are missing.
#' @details A missing three-way component indicates that the residual includes
#'   the three-way interaction; it contributes zero separately to projections.
#' @examples
#' components <- c(person = 2, rater = 0.2, task = 0.3,
#'                 person_rater = 0.4, person_task = 0.5,
#'                 rater_task = 0.1, person_rater_task = NA,
#'                 residual = 0.6)
#' d_study(list(variances = components), c(2, 3), c(2, 4))
#' @export
d_study <- function(g_study, n_raters, n_tasks) {
  valid_counts <- function(x) {
    is.numeric(x) && !is.complex(x) && is.null(dim(x)) && length(x) > 0L &&
      all(is.finite(x)) && all(x >= 1) && all(x == floor(x))
  }
  if (!valid_counts(n_raters) || !valid_counts(n_tasks)) {
    stop("n_raters and n_tasks must be nonempty vectors of positive integers.",
         call. = FALSE)
  }
  needed <- c("person", "rater", "task", "person_rater", "person_task",
              "rater_task", "person_rater_task", "residual")
  if (!is.list(g_study) || !is.numeric(g_study$variances) ||
      is.complex(g_study$variances) || is.null(names(g_study$variances)) ||
      anyDuplicated(names(g_study$variances)) ||
      !all(needed %in% names(g_study$variances))) {
    stop("g_study must contain a named numeric variances vector with all required components.",
         call. = FALSE)
  }
  v <- g_study$variances[needed]
  if (is.na(v["person_rater_task"]) && !is.nan(v["person_rater_task"])) {
    v["person_rater_task"] <- 0
  }
  if (any(!is.finite(v)) || any(v < 0)) {
    stop("Variance components must be finite and nonnegative, except for an NA three-way component.",
         call. = FALSE)
  }
  out <- expand.grid(n_raters = unname(n_raters), n_tasks = unname(n_tasks),
                     KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  nr <- out$n_raters
  nt <- out$n_tasks
  cell <- (v["person_rater_task"] + v["residual"]) / nr / nt
  relative <- v["person_rater"] / nr + v["person_task"] / nt + cell
  absolute <- relative + v["rater"] / nr + v["task"] / nt +
    v["rater_task"] / nr / nt
  universe <- rep(unname(v["person"]), nrow(out))
  rel_denom <- universe + relative
  abs_denom <- universe + absolute
  out$universe_variance <- universe
  out$relative_error_variance <- unname(relative)
  out$absolute_error_variance <- unname(absolute)
  out$generalizability <- ifelse(rel_denom == 0, NA_real_, universe / rel_denom)
  out$dependability <- ifelse(abs_denom == 0, NA_real_, universe / abs_denom)
  out
}
