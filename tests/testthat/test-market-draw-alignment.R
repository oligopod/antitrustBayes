.alignment_fit <- function(market, year, price, ...) {
  local_mocked_bindings(cmdstan_version = function() package_version("2.39.0"),
                        .package = "cmdstanr", .env = parent.frame())
  local_mocked_bindings(
    .run_estimation_backend = function(stan_kernel, stan_data, ...) {
      list(fit = NULL, data = stan_data, fields = names(stan_data),
           retained_shape = c(1L, 1L))
    },
    .package = "antitrustBayes", .env = parent.frame()
  )
  bayes_est(
    prices = rep(price, each = 2L), quantities = rep(1, 2L * length(market)),
    margins = rep(.2, 2L * length(market)),
    market = rep(market, each = 2L), year = rep(year, each = 2L),
    group = rep(c("a", "b"), length(market)), market_side = "output",
    supply_model = "bertrand", quality_parameterization = "sampled",
    share_residual_model = "combined", use_rho = FALSE, use_hmt = FALSE,
    price_standardization = list(center = 0, scale = 1), ...
  )
}

test_that("fixed posterior draws follow numeric market and year IDs through the merger solver", {
  # Unequal cell coverage and reversed row order exercise filters without
  # rebuilding a smaller map. Years 2 and 10 sort differently as strings.
  cell_market <- c(12:1, 10L, 2L)
  cell_year <- c(rep(2L, 12), 10L, 10L)
  cell_price <- 1 + cell_market / 10 + cell_year / 100
  fit <- .alignment_fit(cell_market, cell_year, cell_price)

  keys <- paste(cell_market, match(cell_year, c(2L, 10L)), sep = "_")
  cell_id <- match(keys, sort(keys))
  alpha <- 4 + seq_len(12) / 2
  outside <- .10 + seq_along(keys) / 50
  draws <- list(
    a_market = matrix(alpha, nrow = 1L),
    s0_prob = matrix(outside, nrow = 1L),
    b_quality_all = matrix(0, nrow = 1L, ncol = fit@stan_data$N_quality),
    relative_share_predictor = matrix(0, nrow = 1L, ncol = nrow(fit@data))
  )
  local_mocked_bindings(.posterior_extract = function(...) draws,
                        .package = "antitrustBayes")
  selected <- which(cell_market %in% c(2L, 10L) & cell_year %in% c(2L, 10L))
  ids <- paste(cell_market[selected], cell_year[selected], sep = "_")

  for (anchoring in c("observed", "latent_quality")) {
    result <- simulate(fit, c("a", "a"), n_draws = 1L, market = c(2, 10),
                       year = c(10, 2), mc.cores = 1L, demand_anchoring = anchoring)
    expect_identical(result@market_ids, ids)
    expect_equal(unname(result@n_valid), rep(1L, length(ids)))
    for (j in seq_along(selected)) {
      i <- selected[[j]]
      a <- alpha[cell_market[[i]]]
      s0 <- outside[cell_id[[i]]]
      p0 <- cell_price[[i]]
      # Identical single-product firms merge. In either demand anchor
      # the equal-quantity reference has inside shares (1-s0)/2.
      mc <- p0 - 1 / (a * (1 - (1 - s0) / 2))
      foc <- function(price) {
        s <- plogis(qlogis(1 - s0) - a * (price - p0))
        price - mc - 1 / (a * (1 - s))
      }
      expected <- uniroot(foc, c(p0 - 1, p0 + 1), tol = 1e-12)$root
      id <- ids[[j]]
      expect_equal(abs(result@sims[[id]][[1L]]@slopes$alpha), a)
      expect_equal(1 - sum(result@shares_pre[[id]]), s0, tolerance = 1e-8)
      expect_equal(as.numeric(result@price_post[[id]]), rep(expected, 2L),
                   tolerance = 1e-6)
    }
  }
})

test_that("stored market identities respect factor levels and retain character controls", {
  id <- c("west", "east")
  for (market in list(factor(id, levels = id), id)) {
    fit <- .alignment_fit(market, c(1L, 1L), c(2, 3), use_cutoff = TRUE)
    draws <- list(a_market = matrix(c(4, 7), 1L), s0_prob = matrix(c(.15, .4), 1L),
                  cutoff_share = matrix(c(.2, .4), 1L))
    order <- if (is.factor(market)) levels(market) else sort(id)
    info <- .estimated_simulation_units(fit, id, NULL)$info
    expect_identical(vapply(info, `[[`, "", "unit_id"), id)
    for (unit in info) {
      i <- match(unit$market_id, order)
      p <- .estimated_draw_params(fit, draws, 1L, unit)
      expect_equal(p$alpha, draws$a_market[1, i])
      expect_equal(p$s0, draws$s0_prob[1, i])
      expect_equal(p$cutoff_share, draws$cutoff_share[1, i])
    }
  }
})

test_that("posterior role caches use the selected market's partition", {
  fit <- .alignment_fit(factor(c("east", "west"), levels = c("west", "east")),
                       c(1L, 1L), c(2, 3), structure = "stackelberg",
                       k_support = 1:2, k_prior = c(.5, .5))
  d <- fit@stan_data
  prob <- numeric(length(d$partition_component_k))
  for (i in seq_along(d$partition_unit_start)) {
    p <- seq.int(d$partition_unit_start[[i]], length.out = d$partition_unit_count[[i]])
    prob[p] <- as.numeric(d$partition_component_k[p] == i)
  }
  draws <- list(a_market = matrix(c(4, 7), 1L), s0_prob = matrix(c(.2, .4), 1L),
                posterior_component_prob = matrix(prob, 1L),
                b_quality_all = matrix(0, 1L, d$N_quality),
                relative_share_predictor = matrix(0, 1L, nrow(fit@data)))
  setup <- .estimated_simulation_units(fit, "west", NULL)
  result <- .stack_k_cache(fit, draws, setup, 1L, "map", NULL, 0L)
  expect_identical(result[[1L]], c(west = 1L))
  bridge <- .stack_bridge_units(fit, "west")
  expect_identical(bridge$market_index, 1L)
  expect_identical(bridge$market_year_index, 1L)

  local_mocked_bindings(.posterior_extract = function(...) draws,
                        .package = "antitrustBayes")
  plan <- posterior_policy_draws(fit, n_draws = 1L, role_mapping = "map")
  expect_identical(.lq_validate_plan(fit, plan, role_mapping = "map"), plan)
  plan$roles_use_fitted_market_map <- NULL
  plan$fit_signature$latent_state_fingerprint <- .lq_plan_state_fingerprint(plan)
  expect_error(.lq_validate_plan(fit, plan, role_mapping = "map"), "obsolete role market map")
})

test_that("legacy fits require an unambiguous stored posterior map", {
  fit <- .alignment_fit(c(10L, 2L), c(10L, 2L), c(2, 3))
  expected <- .estimated_simulation_units(fit, NULL, c(2, 10))$info
  fit@data$market_year_idx <- NULL
  fit@stan_data$market <- fit@stan_data$market_year_idx <- NULL
  fit@metadata$market_year_idx <- attr(fit@stan_data, "market_year_idx") <- NULL
  expect_identical(.estimated_simulation_units(fit, NULL, c(2, 10))$info, expected)
  attr(fit@stan_data, "mky_levels") <- NULL
  expect_identical(.estimated_simulation_units(fit, NULL, c(2, 10))$info, expected)
  malformed <- fit
  malformed@stan_data$mky_to_market[] <- 1L
  expect_error(.estimated_simulation_units(malformed, NULL, c(2, 10)),
               "unambiguous fitted market-year map")
  missing_year <- fit
  missing_year@stan_data$mky_to_year <- NULL
  expect_error(.estimated_simulation_units(missing_year, NULL, c(2, 10)),
               "unambiguous fitted market-year map")
  attr(fit@stan_data, "market_levels") <- NULL
  expect_error(.estimated_simulation_units(fit, NULL, c(2, 10)),
               "unambiguous fitted market map")

  fit <- .alignment_fit(c(10L, 2L), c(10L, 2L), c(2, 3))
  fit@data$market_year_idx[1L] <- fit@data$market_year_idx[3L]
  expect_error(.estimated_simulation_units(fit, 10L, 10L),
               "unambiguous fitted market-year map")
  attr(fit@stan_data, "market_levels") <- NULL
  fit@stan_data$market[] <- 1L
  expect_error(.estimated_simulation_units(fit, 10L, 10L),
               "unambiguous fitted market map")
})
