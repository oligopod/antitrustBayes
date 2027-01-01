# Match only the requested simulation unit. Market-year labels can contain
# underscores, so stripping a suffix to infer a market is ambiguous.
.conduct_cached_k <- function(sims, market_id) {
  if (!all(vapply(sims, methods::is, logical(1), "BayesSim")))
    stop("k = TRUE requires BayesSim objects. Supply a named list for numeric draws.")
  roles <- lapply(sims, function(s) {
    cache <- s@metadata$k_cache
    if (is.null(cache)) {
      if (isTRUE(s@metadata$draw_plan$exact_k) ||
          (identical(s@metadata$partition_prior, "ordered_k") &&
           isTRUE(s@metadata$structure %in% c("fringe", "stackelberg"))))
        stop("Missing ordered-k draws. Supply 'k' explicitly.")
      return(NULL)
    }
    id <- if (is.null(market_id)) s@market_ids else as.character(market_id)
    if (length(id) != 1L || !id %in% s@market_ids)
      stop("Select one simulation unit with 'market_id' to resolve k.")
    if (length(cache) != s@n_draws)
      stop("Ordered-k draws do not match the simulation.")
    map <- s@metadata$k_market_by_unit
    market <- if (id %in% names(map)) map[[id]] else id
    vapply(cache, function(x) {
      key <- if (id %in% names(x)) id else market
      if (!is.numeric(x) || sum(names(x) == key, na.rm = TRUE) != 1L)
        stop("No unique ordered-k draw for this unit. Supply 'k' explicitly.")
      x[[key]]
    }, numeric(1), USE.NAMES = FALSE)
  })
  Filter(Negate(is.null), roles)
}

#' Value of learning how firms compete
#'
#' How much would the expected squared error of the posterior mean forecast
#' fall if the analyst learned the conduct class, the exact game, or the
#' number of strategic firms within each game?
#'
#' @param sims Named list of numeric draw vectors or \code{BayesSim} objects,
#'   one per game, for the same outcome and policy.
#' @param weights Model probabilities as in \code{\link{bayes_mixture}}.
#' @param groups Named character vector assigning every game to one class.
#'   Use two classes for a binary question such as whether firms interact.
#' @param k Optional named list of nonnegative integer role counts, one per
#'   original draw in simulation order, for games with strategic partitions.
#'   Omitted games remain unsplit. Counts may be missing for zero-mass draws.
#'   Use \code{TRUE} to read stored counts from ordered role simulations.
#' @param statistic,index,market,market_id,party,levels,draw_weights Passed to
#'   \code{\link{bayes_mixture}}. Select one unit for a multi-market simulation.
#' @details Each reduction is the variance of the corresponding conditional
#'   mean. Learning the game also reveals its class. Learning the partition
#'   reveals both the game and its count, so the same count in two games
#'   identifies two distinct states. The calculation preserves the original
#'   model probabilities and conditions on usable draws within each model.
#' @return A list with \code{summary} reporting incremental and cumulative
#'   variance reductions and cumulative fractions of total variance.
#'   \code{class} and \code{game} are cumulative reductions, \code{game_in_class}
#'   and \code{k_in_game} are incremental gains, and \code{class_over_game}
#'   is the fraction of the game gain captured by the class. The latter is
#'   missing if the game gain is at most \eqn{10^{-12}} of total variance.
#'   Fractions of zero variance are missing. \code{k_in_game} is missing if
#'   no counts were requested. Also returns the forecast \code{mean},
#'   \code{total} variance, \code{within} game variance, \code{residual}
#'   variance after the last disclosure, positive-mass \code{classes},
#'   \code{models}, \code{retained_mass} and \code{excluded_mass}.
#' @examples
#' effects <- list(MC = c(0, 0), B = c(2, 4), BF = c(3, 3, 7, 7))
#' w <- c(MC = .5, B = .25, BF = .25)
#' groups <- c(MC = "independent", B = "price", BF = "price")
#' value <- conduct_value(effects, w, groups, k = list(BF = c(1, 1, 2, 2)))
#' value$summary
#' value$class_over_game
#' @export
conduct_value <- function(sims, weights, groups, k = NULL,
                          statistic = "price_delta", index = "paasche",
                          market = TRUE, market_id = NULL, party = FALSE,
                          levels = FALSE, draw_weights = NULL) {
  ids <- names(sims)
  if (is.null(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids))
    stop("'sims' must have unique nonempty model names.")
  if (!is.character(groups) || !is.null(dim(groups)) || anyNA(groups) ||
      any(!nzchar(trimws(groups))) || anyDuplicated(names(groups)) ||
      !setequal(names(groups), ids))
    stop("'groups' must name every model exactly once and give a nonempty class.")
  mix <- bayes_mixture(sims, weights, statistic = statistic, index = index,
                       market = market, market_id = market_id, party = party,
                       levels = levels, draw_weights = draw_weights)
  models <- mix$models
  models$group <- unname(groups[models$model])
  active <- models[models$weight > 0, , drop = FALSE]
  classes <- lapply(split(active, active$group), function(g) {
    mass <- sum(g$weight)
    mu <- .mixture_mean(g$mean, g$weight)
    data.frame(group = g$group[1L], weight = mass, mean = mu,
               game_in_class = sum(g$weight * (g$mean - mu)^2))
  })
  classes <- do.call(rbind, unname(classes))
  by_class <- sum(classes$weight * (classes$mean - mix$mean)^2)
  in_class <- sum(classes$game_in_class)
  incremental <- c(class = by_class, game = in_class)
  resolved <- c(by_class, mix$between)
  by_k <- NA_real_
  residual <- mix$within

  if (!is.null(k)) {
    if (isTRUE(k)) k <- .conduct_cached_k(sims, market_id)
    if (!is.list(k) || is.data.frame(k) || !length(k) || is.null(names(k)) ||
        anyDuplicated(names(k)) || !all(names(k) %in% ids))
      stop("'k' must identify at least one game by a unique model name.")
    for (id in names(k)) {
      counts <- k[[id]]
      if (!is.numeric(counts) || !is.null(dim(counts)) ||
          length(counts) != models$n_draws[models$model == id])
        stop("'k' needs one numeric count per original draw for ", id, ".")
    }
    by_k <- 0
    residual <- 0
    for (i in seq_len(nrow(active))) {
      id <- active$model[i]
      if (!id %in% names(k)) {
        residual <- residual + active$weight[i] * active$variance[i]
        next
      }
      d <- mix$draws
      d <- d[d$model == id & d$weight > 0, , drop = FALSE]
      counts <- k[[id]][d$position]
      if (any(!is.finite(counts) | counts < 0 | counts != floor(counts)))
        stop("'k' needs finite nonnegative integer counts for retained draws of ", id, ".")
      for (part in split(d, counts)) {
        mass <- sum(part$weight)
        mu <- .mixture_mean(part$value, part$weight)
        by_k <- by_k + mass * (mu - active$mean[i])^2
        residual <- residual + sum(part$weight * (part$value - mu)^2)
      }
    }
    incremental <- c(incremental, k = by_k)
    resolved <- c(resolved, mix$between + by_k)
  }
  summary <- data.frame(information = names(incremental),
                        incremental = unname(incremental), resolved = resolved,
                        fraction = if (mix$variance > 0) resolved / mix$variance else NA_real_)
  list(summary = summary, mean = mix$mean, total = mix$variance,
       class = by_class, game_in_class = in_class, game = mix$between,
       class_over_game = if (mix$between > 1e-12 * mix$variance)
         by_class / mix$between else NA_real_,
       within = mix$within, k_in_game = by_k, residual = residual,
       classes = classes, models = models, retained_mass = mix$retained_mass,
       excluded_mass = mix$excluded_mass)
}
