# Retain draw positions even when an individual estimand is undefined.
.mixture_values <- function(sims, statistic, index, market, market_id, party, levels) {
  sim <- vapply(sims, methods::is, logical(1), "BayesSim")
  if (!any(sim)) {
    if (!identical(statistic, "price_delta"))
      stop("A statistic function requires BayesSim inputs.")
    return(sims)
  }
  if (!all(sim)) stop("Use either BayesSim objects or numeric draw vectors throughout.")
  if (identical(statistic, "price_delta")) {
    if (!isTRUE(market))
      stop("For product effects, supply a statistic function returning one value per draw.")
    for (flag in list(party, levels)) {
      if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
        stop("Use a single TRUE or FALSE for party and levels.")
    }
    if (is.null(market_id)) {
      if (any(vapply(sims, function(s) length(s@market_ids) != 1L, logical(1))))
        stop("Specify market_id for multi-market simulations.")
      market_id <- sims[[1L]]@market_ids[1L]
    }
    mk <- as.character(market_id)
    if (length(mk) != 1L || is.na(mk) ||
        !all(vapply(sims, function(s) mk %in% s@market_ids, logical(1))))
      stop("market_id must identify one common market.")
    labels <- sims[[1L]]@product_labels[[mk]]
    if (!all(vapply(sims, function(s) identical(s@product_labels[[mk]], labels), logical(1))))
      stop("Product labels or ordering differ across models.")
    statistic <- function(s) calcPriceDelta(s, market = TRUE, market_id = mk,
      index = index, party = party, levels = levels, posterior = TRUE)
  }
  if (!is.function(statistic)) stop("Use 'price_delta' or a statistic function.")
  lapply(sims, function(s) {
    x <- statistic(s)
    if (length(x) != s@n_draws)
      stop("The statistic must return one value per requested draw.")
    x
  })
}

# Keep a constant effect exact without subtracting a low-mass outlier.
.mixture_mean <- function(x, w) {
  if (all(x == x[1L])) x[1L] else sum(w * x) / sum(w)
}

# Inverse of the empirical CDF, including any atoms at zero.
.mixture_quantiles <- function(draws, probs) {
  d <- draws[draws$weight > 0, , drop = FALSE]
  d <- d[order(d$value), , drop = FALSE]
  cdf <- cumsum(d$weight)
  cdf <- cdf / cdf[nrow(d)]
  # Normalize within and across models before summing. Roundoff at an
  # exact jump can otherwise move a quantile to the next support point.
  target <- probs * (1 - 4 * .Machine$double.eps)
  at <- 1L + findInterval(target, cdf, left.open = TRUE)
  at[probs == 1] <- nrow(d)
  stats::setNames(d$value[at], paste0(100 * probs, "%"))
}

#' Exact summaries of an empirical posterior mixture
#'
#' Combine one scalar effect per draw across models without resampling.
#' For example, compute the probability of a deposit-rate decline exceeding
#' five percent by setting `threshold = -0.05` and `direction = "below"`.
#'
#' @param sims A list of \code{\linkS4class{BayesSim}} objects for one policy, or a list
#'   of numeric draw vectors already expressed in the same units. Models
#'   can have different numbers of draws.
#' @param weights Model probabilities summing to one. Name both `sims` and
#'   `weights` for matching by model. Otherwise matching is positional.
#' @param statistic For simulations, `"price_delta"` uses \code{\link[antitrust]{calcPriceDelta}}
#'   or supply a function taking one simulation and returning one number
#'   per requested draw in original order, including missing values.
#' @param index,market,market_id,party,levels Options for the default
#'   simulation statistic. Use `market = TRUE` and specify `market_id`
#'   for multi-market simulations. Relative changes are fractions.
#' @param draw_weights Optional list of nonnegative weights in original draw
#'   order, one vector per model. Name the list to match models by name.
#'   Each vector is normalized separately. Defaults to equal draw weights.
#' @param probs Quantile probabilities in the closed unit interval.
#' @param threshold Optional finite cutoff in the units of the effect.
#' @param direction Count effects strictly above or strictly below the cutoff.
#' @details Nonfinite effects receive zero weight. Each model retains its
#'   original probability, spread over its valid draws in proportion to
#'   their original weights. A positive-probability model with no valid
#'   mass stops the calculation. Quantiles use the first observed value
#'   whose cumulative mass reaches the requested probability. Variances
#'   are population moments of the weighted empirical distribution.
#' @return A list with `mean`, `sd`, `variance`, its `within` and `between`
#'   model components, `quantiles`, and `probability` for the requested
#'   threshold. `models` reports moments, counts of positive-weight finite
#'   draws and original mass by model.
#'   `retained_mass` and `excluded_mass` describe original posterior mass
#'   before conditioning. `draws` records model, original position, value
#'   and final joint weight for every draw.
#' @examples
#' effects <- list(Bertrand = c(-0.10, -0.04), Independent = c(0, 0))
#' fit <- bayes_mixture(effects, c(Independent = 0.4, Bertrand = 0.6),
#'                      threshold = -0.05, direction = "below")
#' fit$probability
#' fit$models
#' @export
bayes_mixture <- function(sims, weights, statistic = "price_delta",
                          index = c("paasche", "laspeyres"), market = TRUE,
                          market_id = NULL, party = FALSE, levels = FALSE,
                          draw_weights = NULL, probs = c(.025, .5, .975),
                          threshold = NULL, direction = c("above", "below")) {
  if (!is.list(sims) || is.data.frame(sims) || !length(sims))
    stop("'sims' must be a nonempty list.")
  weights <- .align_model_weights(sims, weights)
  models <- names(sims)
  if (is.null(models)) models <- names(weights)
  if (is.null(models)) models <- as.character(seq_along(sims))
  if (!is.numeric(probs) || !is.null(dim(probs)) || !length(probs) ||
      any(!is.finite(probs)) || any(probs < 0 | probs > 1))
    stop("'probs' must contain probabilities between zero and one.")
  if (!is.null(threshold) && (!is.numeric(threshold) || length(threshold) != 1L ||
                               !is.finite(threshold)))
    stop("'threshold' must be one finite number.")
  direction <- match.arg(direction)
  index <- match.arg(index)
  if (!is.null(draw_weights)) {
    if (!is.list(draw_weights) || is.data.frame(draw_weights) ||
        length(draw_weights) != length(sims))
      stop("'draw_weights' must be a list with one vector per model.")
    if (!is.null(names(draw_weights))) {
      if (!setequal(names(draw_weights), models))
        stop("'draw_weights' names must match the model names.")
      draw_weights <- draw_weights[models]
    }
  }
  values <- .mixture_values(sims, statistic, index, market, market_id, party, levels)
  moments <- draws <- vector("list", length(models))
  for (i in seq_along(models)) {
    x <- values[[i]]
    if (is.logical(x) && is.null(dim(x)) && all(is.na(x))) x <- as.numeric(x)
    if (!is.numeric(x) || !is.null(dim(x)) || !length(x))
      stop("Expected a nonempty numeric draw vector for model ", models[i], ".")
    x <- as.numeric(x)
    n <- length(x)
    w <- if (is.null(draw_weights)) rep(1, n) else draw_weights[[i]]
    if (!is.numeric(w) || !is.null(dim(w)) || length(w) != n ||
        any(!is.finite(w)) || any(w < 0) || !any(w > 0))
      stop("Invalid draw_weights for model ", models[i], ".")
    w <- as.numeric(w) / max(w)
    w <- w / sum(w)
    ok <- is.finite(x) & w > 0
    retained <- min(1, sum(w[ok]))
    excluded <- min(1, sum(w[!ok]))
    if (!any(ok) && weights[i] > 0)
      stop("Positive-weight model ", models[i], " has no valid draw mass.")
    mu <- variance <- NA_real_
    w[!ok] <- 0
    if (any(ok)) {
      w <- w / retained
      mu <- .mixture_mean(x[ok], w[ok])
      variance <- sum(w[ok] * (x[ok] - mu)^2)
    }
    moments[[i]] <- data.frame(model = models[i], weight = weights[i], mean = mu,
      variance = variance, n_draws = n, n_valid = sum(ok), retained_mass = retained,
      excluded_mass = excluded,
      row.names = NULL)
    draws[[i]] <- data.frame(model = models[i], position = seq_len(n), value = x,
      weight = weights[i] * w, row.names = NULL)
  }
  by_model <- do.call(rbind, moments)
  draws <- do.call(rbind, draws)
  active <- by_model[by_model$weight > 0, , drop = FALSE]
  mu <- .mixture_mean(active$mean, active$weight)
  within <- sum(active$weight * active$variance)
  between <- sum(active$weight * (active$mean - mu)^2)
  probability <- NULL
  if (!is.null(threshold)) {
    hit <- if (direction == "above") draws$value > threshold else draws$value < threshold
    probability <- sum(draws$weight[draws$weight > 0 & hit])
  }
  list(mean = mu, sd = sqrt(within + between), variance = within + between,
       within = within, between = between, quantiles = .mixture_quantiles(draws, probs),
       threshold = threshold, direction = direction, probability = probability,
       retained_mass = sum(weights * by_model$retained_mass),
       excluded_mass = sum(weights * by_model$excluded_mass),
       models = by_model, draws = draws)
}
