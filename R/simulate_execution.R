.simulation_owners <- function(value, default, labels, unit_id = NULL) {
  if (is.null(value)) return(as.character(default))
  if (is.matrix(value)) {
    stop("Native counterfactual ownership must be a firm-ID vector.", call. = FALSE)
  }
  location <- if (is.null(unit_id)) "" else paste0(" in '", unit_id, "'")
  products <- names(value)
  if (!is.null(products)) {
    if (!length(products) || anyNA(products) || any(!nzchar(products)) ||
        anyDuplicated(products) || anyNA(labels) || any(!nzchar(labels)) ||
        anyDuplicated(labels) || any(!products %in% labels)) {
      stop("Named ownership must use unique product labels", location,
           ". Supply 'labels' for multiproduct firms.", call. = FALSE)
    }
  } else if (length(value) != length(labels)) {
    stop("'ownerPost' must have one owner per product", location, ".", call. = FALSE)
  }
  if (!is.atomic(value) || !is.null(dim(value)) || anyNA(value) ||
      (is.numeric(value) && any(!is.finite(value))) || !isTRUE(all(nzchar(trimws(as.character(value)))))) {
    stop("Ownership must contain non-empty firm IDs", location, ".", call. = FALSE)
  }
  if (is.null(products)) return(as.character(value))
  owners <- as.character(default)
  owners[match(products, as.character(labels))] <- as.character(value)
  if (anyNA(owners) || any(!nzchar(owners))) {
    stop("Ownership must contain non-empty firm IDs", location, ".", call. = FALSE)
  }
  owners
}

## Prepare one market/year once, outside the posterior draw loop.
.simulation_labels <- function(object, data, native) {
  if (methods::is(object, "BayesSpecifiedFit")) return(object@market$labels)
  if (!native) return(as.character(data$group))
  columns <- intersect(c("labels", "product", "product_id"), names(data))
  if (length(columns)) {
    labels <- as.character(data[[columns[[1L]]]])
    if (!anyNA(labels) && all(nzchar(labels)) && !anyDuplicated(labels)) return(labels)
  }
  paste0("product_", seq_len(nrow(data)))
}

.simulation_unit <- function(object, setup, info, native, ownerPost, mcDelta,
                             subset, insideSize, priceOutside, labels,
                             leadersPost, corePost) {
  select <- function(value, name, default = NULL, scalar = FALSE) {
    if (is.null(value)) return(default)
    .select_unit_arg(value, info$idx, info$unit_id, info$market_id,
                     nrow(setup$data), scalar = scalar, arg = name)
  }
  data <- setup$data[info$idx, , drop = FALSE]
  specified <- methods::is(object, "BayesSpecifiedFit")
  base <- if (specified && !native) object@market else data
  market <- bayes_market(
    prices = base$prices, quantities = base$quantities, margins = base$margins,
    group = base$group, market_side = object@market_side,
    outside_price = select(priceOutside, "priceOutside", unique(base$outside_price), TRUE),
    insideSize = select(insideSize, "insideSize",
                        if (specified) object@market$insideSize else 1, TRUE),
    labels = select(labels, "labels", .simulation_labels(object, data, native))
  )
  # Only positional vectors can be sliced by the fitted data row indices.
  by_product <- function(value, field) {
    if (is.atomic(value) && !is.null(names(value))) value else select(value, field)
  }
  scenario <- by_product(ownerPost, "ownerPost")
  if (!is.null(scenario) && !is.matrix(scenario) &&
      !methods::is(scenario, "Counterfactual")) {
    scenario <- .simulation_owners(scenario, market$group, market$labels, info$unit_id)
  }
  unit <- list(info = info, market = market, scenario = scenario,
               mc_delta = by_product(mcDelta, "mcDelta"), subset = by_product(subset, "subset"))
  if (!native) return(.antitrust_simulation_unit(unit))
  unit$bridge <- list(data = data, idx = info$idx, market = info$market_id,
                      year = info$year_id, market_index = info$market_index,
                      market_year_index = info$market_year_index)
  unit$leaders <- by_product(leadersPost, "leadersPost")
  unit$core <- by_product(corePost, "corePost")
  unit
}

.simulation_params <- function(object, draws, draw_index, info) {
  if (methods::is(object, "BayesSpecifiedFit")) object@params else
    .estimated_draw_params(object, draws, draw_index, info)
}

## Draw position indexes the plan. Draw index identifies the posterior row,
## including when a fork exits before returning its result.
.run_simulation_draws <- function(draw_indices, mc.cores, run_one) {
  failure <- function(e, stage, index) {
    list(result = NULL, error = conditionMessage(e),
         failure_detail = .bayes_sim_failure_detail(e, stage, index))
  }
  safe <- function(pos) {
    index <- draw_indices[[pos]]
    context <- new.env(parent = emptyenv())
    context$stage <- "baseline_construction"
    tryCatch({
      result <- run_one(index, pos, context)
      if (is.null(result)) stop("Simulation returned no result.", call. = FALSE)
      list(result = result, error = NA_character_, failure_detail = NULL)
    }, error = function(e) failure(e, context$stage, index))
  }
  positions <- seq_along(draw_indices)
  raw <- if (length(positions) == 1L || mc.cores == 1L) {
    lapply(positions, safe)
  } else parallel::mclapply(positions, safe, mc.cores = mc.cores)
  valid <- vapply(raw, function(x) {
    is.list(x) && identical(names(x), c("result", "error", "failure_detail")) &&
      is.character(x$error) && length(x$error) == 1L
  }, logical(1))
  for (i in which(!valid)) {
    raw[[i]] <- failure(simpleError("worker process did not return a result"),
                        "worker_process", draw_indices[[i]])
  }
  raw
}

.terminal_model <- function(result) {
  if (methods::is(result, "CounterfactualPath")) {
    antitrust::final_result(result)
  } else {
    result
  }
}

.lineup_baseline <- function(model) {
  base <- attr(model, "equilibrium_baseline", exact = TRUE)
  if (!is.null(base) && !identical(base@labels, model@labels)) base
}

.simulation_matrix_state <- function(model, pre) {
  baseline <- .lineup_baseline(model)
  if (pre && !is.null(baseline)) model <- baseline
  keep <- rep(TRUE, length(model@labels))
  active <- if (!pre && length(model@subset) == length(keep)) model@subset else keep
  if (!pre && !is.null(baseline)) keep <- active
  list(model = model, keep = keep, active = active[keep],
       labels = as.character(model@labels[keep]))
}

# Product identities for explicit entry and exit are known before solving.
# A combination may derive its source products and label from the model.
.planned_simulation_lineups <- function(unit) {
  labels <- as.character(unit$market$labels)
  if (!methods::is(unit$scenario, "Counterfactual")) {
    return(list(pre = labels, post = labels, price = labels))
  }
  active <- rep(TRUE, length(labels))
  steps <- unit$scenario@steps
  for (i in seq_along(steps)) {
    pre <- labels
    changes <- steps[[i]]@changes
    unknown <- list(pre = if (i == length(steps)) pre else character(),
                    post = character())
    if (!is.null(changes$combine)) return(unknown)
    entrants <- vapply(changes$entry, methods::slot, character(1), "label")
    labels <- c(labels, entrants)
    active <- c(active, rep(TRUE, length(entrants)))
    keep <- tryCatch(.stack_native_subset(changes$exit, labels, length(labels)),
                     error = function(e) NULL)
    if (is.null(keep)) return(unknown)
    active <- active & keep
  }
  # A terminal expansion uses the new active lineup. An exit without an
  # expansion retains the same padded product axes as its stored prices.
  post <- if (length(entrants)) labels[active] else labels
  list(pre = pre, post = post, price = labels)
}

.result_values <- function(result, fallback_labels) {
  model <- .terminal_model(result)
  price_pre <- as.numeric(model@pricePre)
  price_post <- as.numeric(model@pricePost)
  shares_pre <- as.numeric(antitrust::calcShares(model, pre = TRUE))
  shares_post <- as.numeric(antitrust::calcShares(model, pre = FALSE))
  baseline <- .lineup_baseline(model)
  if (!is.null(baseline)) {
    idx <- match(model@labels, baseline@labels)
    price_pre <- as.numeric(baseline@pricePre[idx])
    shares_pre <- as.numeric(antitrust::calcShares(baseline, TRUE)[idx])
    shares_pre[is.na(idx)] <- 0
  }
  k <- length(price_post)
  lengths <- c(length(price_pre), length(shares_pre), length(shares_post))
  if (!k || any(lengths != k)) {
    stop("The simulated result has inconsistent product dimensions.")
  }
  labels <- as.character(model@labels)
  if (length(labels) != k) labels <- names(model@pricePost)
  if (is.null(labels) || length(labels) != k) {
    labels <- if (length(fallback_labels) == k) {
      fallback_labels
    } else {
      paste0("product_", seq_len(k))
    }
  }
  list(
    price_pre = price_pre, price_post = price_post,
    shares_pre = shares_pre, shares_post = shares_post,
    labels = labels,
    lineups = list(pre = .simulation_matrix_state(model, TRUE)$labels,
                   post = .simulation_matrix_state(model, FALSE)$labels),
    latent_quality = attr(result, "bayes_latent_quality", exact = TRUE)
  )
}

.assemble_unit <- function(raw, market_object, draw_indices = NULL, lineups = NULL) {
  results <- lapply(raw, `[[`, "result")
  failures <- vapply(raw, `[[`, character(1), "error")
  failure_details <- lapply(raw, function(x) x$failure_detail)
  values <- vector("list", length(results))
  reference_labels <- NULL
  reference_lineups <- NULL
  assembly_failure <- function(error, i) .bayes_sim_failure_detail(
    error, "result_assembly",
    if (is.null(draw_indices)) NA_integer_ else draw_indices[[i]])

  for (i in seq_along(results)) {
    if (is.null(results[[i]])) next
    values[i] <- list(tryCatch(
      .result_values(results[[i]], market_object$labels),
      error = function(e) {
        failures[[i]] <<- conditionMessage(e)
        failure_details[[i]] <<- assembly_failure(e, i)
        results[i] <<- list(NULL)
        NULL
      }
    ))
    if (is.null(values[[i]])) next
    if (is.null(reference_labels)) {
      reference_labels <- values[[i]]$labels
      reference_lineups <- values[[i]]$lineups
    } else if (!identical(values[[i]]$labels, reference_labels)) {
      failures[[i]] <- "The simulated result has inconsistent product labels or dimensions."
      failure_details[[i]] <- assembly_failure(simpleError(failures[[i]]), i)
      results[i] <- list(NULL)
      values[i] <- list(NULL)
    }
  }

  if (is.null(reference_labels)) reference_labels <- lineups$price %||% market_object$labels
  n <- length(results)
  k <- length(reference_labels)
  empty <- matrix(NA_real_, nrow = n, ncol = k,
                  dimnames = list(NULL, reference_labels))
  price_pre <- price_post <- shares_pre <- shares_post <- empty
  for (i in seq_along(values)) {
    if (is.null(values[[i]])) next
    price_pre[i, ] <- values[[i]]$price_pre
    price_post[i, ] <- values[[i]]$price_post
    shares_pre[i, ] <- values[[i]]$shares_pre
    shares_post[i, ] <- values[[i]]$shares_post
  }
  relative_change <- .relative_price_change(price_pre, price_post)
  list(
    results = results,
    failures = failures, failure_details = failure_details,
    undefined_relative_change = relative_change$undefined,
    signed_relative_change = is.finite(price_pre) & price_pre < 0 &
      is.finite(price_post),
    labels = reference_labels,
    lineups = reference_lineups %||% lineups[c("pre", "post")],
    price_pre = price_pre,
    price_post = price_post,
    price_change = relative_change$value,
    shares_pre = shares_pre,
    shares_post = shares_post,
    latent_diagnostics = lapply(values, function(x) {
      if (is.null(x)) NULL else x$latent_quality
    }),
    n_valid = as.integer(sum(vapply(results, Negate(is.null), logical(1))))
  )
}

.assemble_simulation <- function(object, units, draw_indices, n_total, policy,
                                 demand_anchoring, plan, call) {
  field <- function(name) lapply(units, `[[`, name)
  n_valid <- vapply(units, `[[`, integer(1), "n_valid")
  n_requested <- length(draw_indices) * length(units)
  n_failed <- n_requested - sum(n_valid)
  native <- !is.null(policy$structure)
  if (n_failed) {
    warning(n_failed, " of ", n_requested,
            if (native) " native hard-role simulations failed. Inspect simulation_diagnostics(result)."
            else " unit-draw simulations failed. Inspect simulation_diagnostics(result) for details.",
            call. = FALSE)
  }
  metadata <- object@metadata
  if (native) {
    metadata$simulation_route <- if (policy$structure == "stackelberg") {
      "coordination::stackelberg_simulate"
    } else "coordination::core_fringe_simulate"
    metadata[names(policy$roles)] <- policy$roles
  } else {
    metadata$simulation_route <- "antitrust::simulate"
    metadata$fit_class <- class(object)[[1L]]
    metadata$source_supply_model <- object@supply_model
  }
  price_pre <- field("price_pre")
  price_post <- field("price_post")
  metadata$price_domain <- policy$price_domain
  metadata$posterior_draws_available <- n_total
  metadata$posterior_draws_requested <- length(draw_indices)
  metadata$draw_indices <- as.integer(draw_indices)
  metadata$product_lineups <- field("lineups")
  metadata$demand_anchoring <- demand_anchoring
  metadata$draw_plan <- plan$metadata
  metadata$latent_diagnostics <- field("latent_diagnostics")
  metadata$nonpositive_rates <- list(
    pre = lapply(price_pre, function(x) is.finite(x) & x <= 0),
    post = lapply(price_post, function(x) is.finite(x) & x <= 0))
  metadata$failure_details <- field("failure_details")
  metadata$undefined_relative_price_change <- field("undefined_relative_change")
  metadata$signed_relative_price_change <- field("signed_relative_change")
  metadata$price_level_change <- Map(`-`, price_post, price_pre)
  metadata$policy_distribution_conditioning <- if (n_failed) {
    "successful_draws_only"
  } else "all_requested_draws"
  methods::new(
    "BayesSim", sims = field("results"), price_pre = price_pre,
    price_post = price_post, price_change = field("price_change"),
    shares_pre = field("shares_pre"), shares_post = field("shares_post"),
    market_ids = names(units), product_labels = field("labels"),
    n_draws = as.integer(length(draw_indices)), n_valid = n_valid,
    failures = field("failures"), call = call, metadata = metadata)
}
