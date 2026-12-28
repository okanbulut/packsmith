#' Path Mediation and Moderation Effects
#'
#' Fits an observed-variable linear path model and obtains percentile bootstrap
#' intervals for path, indirect, and conditional effects.
#'
#' @param data A data frame containing the model variables.
#' @param x Name of the numeric predictor.
#' @param y Name of the numeric outcome.
#' @param mediators Names of numeric mediators in hypothesized path order.
#' @param moderators A named list specifying moderated paths. Names may be
#'   paths such as "x -> m", with moderator names as values, or moderator
#'   names, with a source and destination pair or path strings as values.
#'   Defaults to NULL.
#' @param covariates Names of covariates included in every equation. Defaults
#'   to NULL. Numeric, logical, character, and factor variables are supported.
#' @param moderator_values Named list of values for the moderators. Unspecified
#'   numeric moderators use their mean and mean plus or minus one standard
#'   deviation; categorical moderators use their observed levels.
#' @param bootstrap Number of bootstrap samples, default 1000.
#' @param level Confidence level for percentile intervals, default 0.95.
#' @return A list containing an effects data frame and bootstrap_info. The
#'   latter reports requested, successful, and failed replicates and rows_removed.
#' @details Each mediator is regressed on the predictor, all preceding
#'   mediators, and covariates. The outcome is regressed on the predictor,
#'   all mediators, and covariates. Categorical variables use treatment coding,
#'   with the first observed factor level as reference. Moderators enter as
#'   main effects and additive two-way interactions on specified paths.
#'   Unconditional coefficients and indirect effects are evaluated at zero
#'   for numeric moderators and the reference level for categorical moderators.
#'   Conditional effects use all combinations of requested moderator values.
#'   The model assumes linear relationships and independent observations.
#'   Causal interpretations require additional assumptions, including no
#'   unmeasured confounding of the modeled relationships. Intervals require at
#'   least 20 successful bootstrap fits and enough fits to resolve the requested
#'   tail probability. Set the random seed before calling for reproducibility.
#' @examples
#' d <- data.frame(x = stats::rnorm(60), w = stats::rnorm(60))
#' d$m <- 0.5 * d$x + stats::rnorm(60)
#' d$y <- 0.4 * d$m + 0.3 * d$x * d$w + stats::rnorm(60)
#' ans <- path_effects(d, "x", "y", "m",
#'                     moderators = list(w = c("x", "m")), bootstrap = 25)
#' @export
path_effects <- function(data, x, y, mediators, moderators = NULL,
                         covariates = NULL, moderator_values = NULL,
                         bootstrap = 1000, level = 0.95) {
  scalar_name <- function(z) is.character(z) && length(z) == 1L &&
    !is.na(z) && nzchar(z)
  if (!is.data.frame(data) || anyDuplicated(names(data)) ||
      anyNA(names(data)) || any(!nzchar(names(data))))
    stop("data must be a data frame with unique, nonempty column names.")
  if (!scalar_name(x) || !scalar_name(y) || !is.character(mediators) ||
      !length(mediators) || anyNA(mediators) || any(!nzchar(mediators)))
    stop("Supply x, y, and at least one mediator as nonempty column names.")
  if (length(mediators) > 10L)
    stop("At most 10 mediators are supported; the number of paths grows exponentially.")
  if (is.null(covariates)) covariates <- character()
  if (!is.character(covariates) || anyNA(covariates) ||
      any(!nzchar(covariates)) || anyDuplicated(covariates))
    stop("covariates must be a character vector of distinct column names.")
  nodes <- c(x, mediators, y)
  if (anyDuplicated(nodes) || length(intersect(nodes, covariates)))
    stop("The predictor, outcome, mediators, and covariates must be distinct.")
  if (any(grepl(" -> ", nodes, fixed = TRUE)))
    stop("Model variable names must not contain ' -> '.")
  if (length(bootstrap) != 1L || !is.numeric(bootstrap) ||
      !is.finite(bootstrap) || bootstrap < 1 || bootstrap != floor(bootstrap) ||
      bootstrap > .Machine$integer.max)
    stop("bootstrap must be a positive integer.")
  if (length(level) != 1L || !is.numeric(level) || !is.finite(level) ||
      level <= 0 || level >= 1)
    stop("level must be a number strictly between 0 and 1.")

  paths <- list()
  for (j in 2:length(nodes)) {
    for (i in seq_len(j - 1L)) {
      key <- paste(nodes[i], nodes[j], sep = " -> ")
      paths[[key]] <- list(from = nodes[i], to = nodes[j], mods = character(),
                           interactions = list())
    }
  }
  if (is.null(moderators)) moderators <- list()
  if (!is.list(moderators) || (length(moderators) &&
      (is.null(names(moderators)) || anyNA(names(moderators)) ||
       any(!nzchar(names(moderators))) || anyDuplicated(names(moderators)))))
    stop("moderators must be a named list.")
  if (length(moderators) && any(!vapply(moderators, function(z)
      is.character(z) && length(z) > 0L && !anyNA(z) &&
      all(nzchar(z)) && !anyDuplicated(z), logical(1))))
    stop("Each moderators entry must be a nonempty character vector without duplicates.")
  if (length(moderators)) {
    path_named <- names(moderators) %in% names(paths)
    if (all(path_named)) {
      for (key in names(moderators)) paths[[key]]$mods <- moderators[[key]]
    } else if (!any(path_named)) {
      for (nm in names(moderators)) {
        specified <- moderators[[nm]]
        if (length(specified) == 2L && all(specified %in% nodes))
          specified <- paste(specified[1L], specified[2L], sep = " -> ")
        if (any(!specified %in% names(paths)))
          stop("For moderator '", nm, "', supply a modeled source and destination or modeled path strings.")
        for (key in specified)
          paths[[key]]$mods <- c(paths[[key]]$mods, nm)
      }
    } else {
      stop("Use either path names or moderator names consistently in moderators.")
    }
  }
  mod_names <- unique(unlist(lapply(paths, `[[`, "mods"), use.names = FALSE))
  if (length(intersect(mod_names, c(nodes, covariates))))
    stop("Moderators must be distinct from model variables and covariates.")
  used <- unique(c(nodes, covariates, mod_names))
  absent <- setdiff(used, names(data))
  if (length(absent)) stop("Columns not found: ", paste(absent, collapse = ", "))
  if (any(!vapply(data[nodes], is.numeric, logical(1))))
    stop("x, y, and mediators must be numeric.")
  allowed <- vapply(data[used], function(z) is.numeric(z) || is.logical(z) ||
                      is.factor(z) || is.character(z), logical(1))
  if (!all(allowed)) stop("Model variables must be numeric, logical, character, or factor.")
  if (is.null(moderator_values)) moderator_values <- list()
  if (!is.list(moderator_values) || (length(moderator_values) &&
      (is.null(names(moderator_values)) || anyNA(names(moderator_values)) ||
       any(!nzchar(names(moderator_values))) || anyDuplicated(names(moderator_values)))))
    stop("moderator_values must be a named list.")
  if (length(setdiff(names(moderator_values), mod_names)))
    stop("moderator_values contains a name not used as a moderator.")

  keep <- stats::complete.cases(data[used])
  removed <- sum(!keep)
  data <- data[keep, used, drop = FALSE]
  if (!nrow(data)) stop("No complete observations remain.")
  for (nm in used) {
    if (is.numeric(data[[nm]]) && any(!is.finite(data[[nm]])))
      stop("Non-finite values found in column: ", nm)
  }

  # Internal names avoid interpreting user-supplied names as model syntax.
  internal <- paste0("v", seq_along(nodes))
  names(internal) <- nodes
  work <- as.data.frame(data[nodes])
  names(work) <- unname(internal)
  columns <- list()
  column_count <- 0L
  add_column <- function(value) {
    column_count <<- column_count + 1L
    nm <- paste0("a", column_count)
    columns[[nm]] <<- as.numeric(value)
    nm
  }
  encode <- function(nm) {
    z <- data[[nm]]
    if (is.numeric(z)) return(list(names = add_column(z), levels = NULL))
    if (is.factor(z)) {
      lev <- levels(droplevels(z))
    } else {
      lev <- sort(unique(as.character(z)))
    }
    if (length(lev) < 2L)
      stop("Categorical variable must have at least two observed levels: ", nm)
    ids <- vapply(lev[-1L], function(a) add_column(as.character(z) == a), character(1))
    list(names = unname(ids), levels = lev)
  }
  encoded <- lapply(c(covariates, mod_names), encode)
  names(encoded) <- c(covariates, mod_names)

  values <- list()
  for (nm in mod_names) {
    z <- data[[nm]]
    val <- moderator_values[[nm]]
    lev <- encoded[[nm]]$levels
    if (is.null(val)) {
      if (is.null(lev)) {
        s <- stats::sd(z)
        if (!is.finite(s)) stop("Cannot calculate moderator standard deviation: ", nm)
        val <- unique(c(mean(z) - s, mean(z), mean(z) + s))
      } else val <- lev
    }
    if (!length(val) || anyNA(val)) stop("Moderator values must be nonempty and nonmissing: ", nm)
    if (is.null(lev)) {
      if (!is.numeric(val) || any(!is.finite(val)))
        stop("Values for a numeric moderator must be finite numbers: ", nm)
    } else {
      val <- as.character(val)
      if (any(!val %in% lev)) stop("Unknown categorical moderator level: ", nm)
    }
    values[[nm]] <- unique(val)
  }
  if (length(values) && prod(vapply(values, length, integer(1))) > 1000)
    stop("At most 1000 combinations of moderator values are supported.")
  grid <- if (length(values)) {
    do.call(expand.grid, c(values, list(KEEP.OUT.ATTRS = FALSE,
                                        stringsAsFactors = FALSE)))
  } else data.frame(.row = 1L)

  cov_columns <- unlist(lapply(encoded[covariates], `[[`, "names"), use.names = FALSE)
  equation_cov <- setNames(vector("list", length(nodes) - 1L), internal[-1L])
  equation_design <- equation_cov
  for (target in nodes[-1L]) {
    keys <- names(paths)[vapply(paths, function(p) identical(p$to, target), logical(1))]
    eq_mods <- unique(unlist(lapply(paths[keys], `[[`, "mods"), use.names = FALSE))
    mod_columns <- unlist(lapply(encoded[eq_mods], `[[`, "names"), use.names = FALSE)
    interaction_columns <- character()
    for (key in keys) {
      for (nm in paths[[key]]$mods) {
        source <- data[[paths[[key]]$from]]
        ids <- vapply(encoded[[nm]]$names, function(a)
          add_column(source * columns[[a]]), character(1))
        paths[[key]]$interactions[[nm]] <- unname(ids)
        interaction_columns <- c(interaction_columns, ids)
      }
    }
    dst <- internal[[target]]
    equation_cov[[dst]] <- c(cov_columns, mod_columns, interaction_columns)
    sources <- vapply(paths[keys], function(p) internal[[p$from]], character(1))
    equation_design[[dst]] <- c(unname(sources), equation_cov[[dst]])
  }
  if (length(columns)) work <- cbind(work, as.data.frame(columns, check.names = FALSE))

  # Every nonempty ordered mediator subset defines one specific indirect path.
  subsets <- unlist(lapply(seq_along(mediators), function(k)
    utils::combn(mediators, k, simplify = FALSE)), recursive = FALSE)
  routes <- lapply(subsets, function(s) c(x, s, y))
  route_keys <- lapply(routes, function(r)
    paste(r[-length(r)], r[-1L], sep = " -> "))
  model <- c(paste(internal[[x]], internal[[y]], sep = " -> "),
             vapply(routes, function(r) paste(unname(internal[r]), collapse = " -> "),
                    character(1)))
  design_ok <- function(rows) {
    all(vapply(names(equation_design), function(dst) {
      a <- cbind(1, as.matrix(work[rows, equation_design[[dst]], drop = FALSE]))
      nrow(a) > ncol(a) && qr(a)$rank == ncol(a)
    }, logical(1)))
  }
  if (!design_ok(seq_len(nrow(work))))
    stop("A model equation is rank deficient or has no residual degrees of freedom; check variables and sample size.")

  fit <- manymome::q_mediation(x = internal[[x]], y = internal[[y]],
    model = model, cov = equation_cov, data = work, boot_ci = FALSE,
    mc_ci = FALSE, fit_method = "lm", parallel = FALSE, progress = FALSE)
  fitted_models <- manymome::get_fit(fit)
  if (!is.list(fitted_models) || !all(names(equation_design) %in% names(fitted_models)))
    stop("manymome did not return the expected named regression fits.")
  coefficients <- lapply(names(equation_design), function(dst) {
    b <- stats::coef(fitted_models[[dst]])
    required <- c("(Intercept)", equation_design[[dst]])
    if (is.null(names(b)) || !all(required %in% names(b)) ||
        any(!is.finite(b[required])))
      stop("manymome returned missing or invalid coefficients for equation: ", dst)
    b[required]
  })
  names(coefficients) <- names(equation_design)

  effect_table <- function(coefs) {
    rows <- list()
    add <- function(effect, path, mods, estimate) {
      rows[[length(rows) + 1L]] <<- list(effect = effect, path = path,
        moderator_values = mods, estimate = unname(estimate))
    }
    slope <- function(key, setting = NULL) {
      p <- paths[[key]]
      b <- coefs[[internal[[p$to]]]]
      out <- b[[internal[[p$from]]]]
      if (!is.null(setting)) for (nm in p$mods) {
        ids <- p$interactions[[nm]]
        lev <- encoded[[nm]]$levels
        z <- setting[[nm]]
        weights <- if (is.null(lev)) as.numeric(z) else as.numeric(lev[-1L] == z)
        out <- out + sum(b[ids] * weights)
      }
      out
    }
    for (key in names(paths)) {
      add("path", key, "", slope(key))
      p <- paths[[key]]
      for (nm in p$mods) {
        ids <- p$interactions[[nm]]
        lev <- encoded[[nm]]$levels
        for (i in seq_along(ids)) {
          label <- if (is.null(lev)) nm else paste0(nm, "=", lev[i + 1L])
          add("interaction", paste0(key, " : ", label), "",
              coefs[[internal[[p$to]]]][[ids[i]]])
        }
      }
    }
    indirect <- vapply(route_keys, function(keys) prod(vapply(keys, slope, numeric(1))), numeric(1))
    route_labels <- vapply(routes, paste, collapse = " -> ", character(1))
    for (i in seq_along(routes)) add("indirect", route_labels[i], "", indirect[i])
    add("total_indirect", paste(x, y, sep = " -> "), "", sum(indirect))
    if (length(mod_names)) for (g in seq_len(nrow(grid))) {
      setting <- as.list(grid[g, , drop = FALSE])
      label <- paste(paste0(names(setting), "=", vapply(setting, as.character, character(1))),
                     collapse = ", ")
      for (key in names(paths)) if (length(paths[[key]]$mods))
        add("conditional_path", key, label, slope(key, setting))
      ind <- vapply(route_keys, function(keys)
        prod(vapply(keys, function(key) slope(key, setting), numeric(1))), numeric(1))
      for (i in seq_along(routes)) add("conditional_indirect", route_labels[i], label, ind[i])
      add("conditional_total_indirect", paste(x, y, sep = " -> "), label, sum(ind))
    }
    data.frame(effect = vapply(rows, `[[`, character(1), "effect"),
      path = vapply(rows, `[[`, character(1), "path"),
      moderator_values = vapply(rows, `[[`, character(1), "moderator_values"),
      estimate = vapply(rows, `[[`, numeric(1), "estimate"),
      stringsAsFactors = FALSE)
  }
  result <- effect_table(coefficients)
  draws <- matrix(NA_real_, nrow = bootstrap, ncol = nrow(result))
  successful <- 0L
  for (i in seq_len(bootstrap)) {
    rows <- sample.int(nrow(work), nrow(work), replace = TRUE)
    if (!design_ok(rows)) next
    b <- lapply(names(equation_design), function(dst) {
      a <- cbind(`(Intercept)` = 1, as.matrix(work[rows, equation_design[[dst]], drop = FALSE]))
      stats::lm.fit(a, work[[dst]][rows])$coefficients
    })
    names(b) <- names(equation_design)
    if (any(!is.finite(unlist(b, use.names = FALSE)))) next
    draw <- effect_table(b)$estimate
    if (any(!is.finite(draw))) next
    successful <- successful + 1L
    draws[successful, ] <- draw
  }
  failed <- bootstrap - successful
  if (failed) warning(failed, " bootstrap replicate(s) failed due to rank deficiency or non-finite estimates.")
  result$conf_low <- result$conf_high <- NA_real_
  minimum <- max(20, ceiling(2 / (1 - level)))
  if (successful < minimum) {
    warning("Too few successful bootstrap fits for intervals; at least ", minimum, " are required.")
  } else {
    probs <- c((1 - level) / 2, 1 - (1 - level) / 2)
    limits <- vapply(seq_len(ncol(draws)), function(j)
      stats::quantile(draws[seq_len(successful), j], probs = probs, names = FALSE), numeric(2))
    result$conf_low <- limits[1L, ]
    result$conf_high <- limits[2L, ]
  }
  list(effects = result, bootstrap_info = list(requested = as.integer(bootstrap),
    successful = successful, failed = failed, rows_removed = removed))
}
