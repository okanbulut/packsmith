#' Generate Draft Survey Items
#'
#' Combine a domain and its aspects with question templates. The resulting
#' draft items require expert review and testing for relevance and validity;
#' the supplied phrases must fit the templates grammatically.
#'
#' @param domain One nonempty character string naming the domain.
#' @param aspects A character vector of nonempty aspect phrases. Defaults to
#'   the domain.
#' @param templates A character vector of nonempty templates. Each template
#'   must contain an aspect or domain placeholder; no other placeholders are
#'   allowed. Doubled braces represent literal braces.
#' @return A data frame with character columns item_id, domain, aspect,
#'   template, and question. Rows are ordered by aspect and then template.
#' @examples
#' generate_items(
#'   "workplace belonging",
#'   c("acceptance by colleagues", "support from colleagues")
#' )
#' @export
generate_items <- function(
    domain,
    aspects = domain,
    templates = c("How often do you experience {aspect}?",
                  "To what extent do you experience {aspect}?")) {
  if (missing(domain) || !is.character(domain) || length(domain) != 1L ||
      is.na(domain) || !nzchar(trimws(domain))) {
    stop("domain must be one nonempty, non-missing character string.",
         call. = FALSE)
  }
  if (!is.character(aspects) || length(aspects) == 0L ||
      anyNA(aspects) || any(!nzchar(trimws(aspects)))) {
    stop("aspects must be a nonempty character vector of nonempty, non-missing phrases.",
         call. = FALSE)
  }
  if (!is.character(templates) || length(templates) == 0L ||
      anyNA(templates) || any(!nzchar(trimws(templates)))) {
    stop("templates must be a nonempty character vector of nonempty, non-missing templates.",
         call. = FALSE)
  }
  for (i in seq_along(templates)) {
    validate_item_template(templates[[i]], i)
  }

  aspect_rows <- rep(aspects, each = length(templates))
  template_rows <- rep(templates, times = length(aspects))
  questions <- vapply(seq_along(aspect_rows), function(i) {
    as.character(glue::glue_data(
      list(domain = domain, aspect = aspect_rows[[i]]),
      template_rows[[i]], .envir = emptyenv(), .trim = FALSE
    ))
  }, character(1))

  data.frame(
    item_id = paste0("item_", seq_along(aspect_rows)),
    domain = rep(domain, length(aspect_rows)),
    aspect = aspect_rows,
    template = template_rows,
    question = questions,
    stringsAsFactors = FALSE
  )
}

#' @noRd
validate_item_template <- function(template, index) {
  chars <- strsplit(template, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  i <- 1L
  has_placeholder <- FALSE
  while (i <= n) {
    if (chars[[i]] == "{") {
      if (i < n && chars[[i + 1L]] == "{") {
        i <- i + 2L
      } else if (substr(template, i, i + 7L) %in% c("{aspect}", "{domain}")) {
        has_placeholder <- TRUE
        i <- i + 8L
      } else {
        stop(sprintf("Template %d has an unsupported or malformed placeholder; use {aspect} or {domain}.", index),
             call. = FALSE)
      }
    } else if (chars[[i]] == "}") {
      if (i < n && chars[[i + 1L]] == "}") {
        i <- i + 2L
      } else {
        stop(sprintf("Template %d has an unmatched closing brace.", index),
             call. = FALSE)
      }
    } else {
      i <- i + 1L
    }
  }
  if (!has_placeholder) {
    stop(sprintf("Template %d must contain {aspect} or {domain}.", index),
         call. = FALSE)
  }
  invisible(NULL)
}
