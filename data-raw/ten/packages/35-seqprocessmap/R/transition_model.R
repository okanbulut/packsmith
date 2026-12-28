#' Estimate an action transition model
#'
#' Fits a first-order Markov model by maximum likelihood, pooling transitions
#' across respondents and positions.
#'
#' @param sequences A list of character vectors, one ordered action sequence per respondent.
#' @return A list containing count and probability matrices, with origins as
#'   rows and destinations as columns, and an integer n_transitions. Rows with
#'   no outgoing transitions have NA probabilities.
#' @details An NA action breaks a sequence. Transitions involving or crossing
#'   missing actions are excluded. The model assumes the next action depends
#'   only on the current action and that transition probabilities are common
#'   across respondents and positions.
#' @examples
#' sequences <- list(c("open", "edit", "open"),
#'                   c("edit", NA_character_, "open", "edit"))
#' transition_model(sequences)
#' @export
transition_model <- function(sequences) {
  if (!is.list(sequences) || is.data.frame(sequences) ||
      any(!vapply(sequences, function(x) is.character(x) && is.null(dim(x)), logical(1)))) {
    stop("sequences must be a list of character vectors, one per respondent.")
  }
  actions <- unique(unlist(sequences, use.names = FALSE))
  actions <- sort(actions[!is.na(actions)])
  count <- matrix(0L, length(actions), length(actions),
                  dimnames = list(actions, actions))
  probability <- matrix(NA_real_, length(actions), length(actions),
                        dimnames = list(actions, actions))

  segments <- list()
  for (x in sequences) {
    observed <- !is.na(x)
    groups <- split(x[observed], cumsum(!observed)[observed])
    for (group in groups) {
      if (length(group) >= 2L) segments[[length(segments) + 1L]] <- unname(group)
    }
  }
  if (!length(segments)) {
    return(list(count = count, probability = probability, n_transitions = 0L))
  }

  pairs <- do.call(rbind, lapply(segments, function(x) {
    cbind(x[-length(x)], x[-1L])
  }))
  counts <- markovchain::createSequenceMatrix(
    pairs, toRowProbs = FALSE, sanitize = FALSE, possibleStates = actions
  )
  if (!is.matrix(counts) || is.null(rownames(counts)) || is.null(colnames(counts)) ||
      !all(actions %in% rownames(counts)) || !all(actions %in% colnames(counts))) {
    stop("markovchain::createSequenceMatrix returned counts without the expected action names.")
  }
  count[,] <- counts[actions, actions, drop = FALSE]
  total <- sum(count)
  if (total > .Machine$integer.max) {
    stop("Too many transitions to represent n_transitions as an integer.")
  }

  fit <- markovchain::markovchainFit(
    segments, method = "mle", byrow = TRUE, confint = FALSE,
    sanitize = FALSE, possibleStates = actions
  )
  if (is.null(fit$estimate) || !isS4(fit$estimate) ||
      !("transitionMatrix" %in% methods::slotNames(fit$estimate))) {
    stop("markovchain::markovchainFit returned no transitionMatrix in its estimate.")
  }
  fitted <- methods::slot(fit$estimate, "transitionMatrix")
  if (!is.matrix(fitted) || is.null(rownames(fitted)) || is.null(colnames(fitted)) ||
      !all(actions %in% rownames(fitted)) || !all(actions %in% colnames(fitted))) {
    stop("The fitted transition matrix does not contain the expected action names.")
  }
  probability[,] <- fitted[actions, actions, drop = FALSE]
  probability[rowSums(count) == 0L, ] <- NA_real_
  list(count = count, probability = probability, n_transitions = as.integer(total))
}
