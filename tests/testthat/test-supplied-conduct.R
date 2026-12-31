smooth_market <- function() {
  bayes_market(prices = c(2, 2, 2), quantities = c(1, 1, 2),
               margins = rep(.25, 3), group = c("a", "b", "c"),
               outside_price = 1, market_side = "output", insideSize = 4)
}

test_that("explicit smooth fringe uses the same cutoff in summaries and simulations", {
  m <- smooth_market()
  for (demand in list(list(alpha = 2), list(gamma = 3))) {
    args <- c(demand, list(s0 = .2, supply_model = 1L, structure = "fringe",
                           partition_prior = "cutoff", cutoff_share = .25))
    p <- do.call(bayes_params, args)
    fit <- bayes_specify(p, m)
    summary <- bayes_cutoff_summary(fit)$by_market_year
    expect_equal(unname(sort(summary$smooth_role_probability[[1L]])),
                 c(.5, .5, stats::plogis(.25 / .2)))
    run <- function(f) simulate(f, antitrust::counterfactual(costs = c(a = -.03)),
                                mc.cores = 1L, demand_anchoring = "observed")
    stale <- fit
    stale@params$use_cutoff <- FALSE
    expect_error(run(stale), "Rebuild")
    out <- run(fit)
    expect_equal(as.integer(out@n_valid), 1L)
    obj <- out@sims[[1L]][[1L]]
    # Conditional market share 1/4 and unconditional share 1/5. The cutoff
    # is the midpoint of the smooth rule, so the two inverse margins get
    # equal weight. All inside prices are 2 and the outside price is 1.
    expected <- if (!is.null(demand$alpha)) 1 / (2 * .9) else
      2 / (3 - (2 / 9))
    expect_equal(unname(antitrust::calcMargins(obj, TRUE, level = TRUE)[1]),
                 expected, tolerance = 1e-9)
    check <- antitrust::checkEquilibrium(out)
    expect_setequal(check$stage, c("pre", "post"))
    expect_true(all(check$status == "pass"))
    obj@mcPost[1L] <- obj@mcPost[1L] + .1
    bad <- antitrust::checkEquilibrium(obj)
    expect_identical(bad$stage[bad$status == "fail"], "post")
    explicit <- do.call(bayes_params, c(args, list(use_cutoff = TRUE)))
    expect_equal(out@price_post, run(bayes_specify(explicit, m))@price_post,
                 tolerance = 1e-8)
    expect_error(do.call(bayes_params, c(args, list(use_cutoff = FALSE))),
                 "conflicts")
  }
})

bargaining_draws <- function() {
  list(bayes_params(alpha = 2, s0 = .2, supply_model = 5L, bargaining_power = .25),
       bayes_params(gamma = 3, s0 = .2, supply_model = 5L, bargaining_power = .25,
                    structure = "fringe", partition_prior = "cutoff", cutoff_share = .25))
}

test_that("common power changes the custom equation and persists across steps", {
  change <- antitrust::counterfactual(bargaining = rep(.45, 3))
  for (params in bargaining_draws()) {
    fit <- bayes_specify(params, smooth_market())
    out <- simulate(fit, change, mc.cores = 1L)
    obj <- out@sims[[1L]][[1L]]
    expect_equal(obj@mcPost, obj@mcPre)
    expect_true(all(obj@pricePost < obj@pricePre))
    ces <- identical(params$demand_model, "ces")
    # Single-product firms. Compute the two equations from stage-specific
    # demand and power, independently of calcMargins().
    for (pre in c(TRUE, FALSE)) {
      beta <- if (pre) .25 else .45
      price <- if (pre) obj@pricePre else obj@pricePost
      s <- antitrust::calcShares(obj, pre = pre, revenue = ces)
      margin <- if (ces) {
        w <- stats::plogis((.25 - s / sum(s)) / .2)
        price / (w * 3 + (1 - w) * (3 - 2 * s) / (1 - beta))
      } else {
        1 / (2 * (1 - s + beta / (1 - beta) * s / -log1p(-s)))
      }
      expect_equal(unname(price - obj@mcPre), unname(margin), tolerance = 1e-6)
    }
    checks <- antitrust::checkEquilibrium(out, level = "full")
    expect_true(all(checks$status[checks$check == "conduct_margin"] == "pass"))
    expect_equal(sum(checks$status == "unavailable"), 2L)
    path <- simulate(fit, antitrust::add_step(change, costs = rep(0, 3)), mc.cores = 1L)
    expect_equal(path@price_post, out@price_post, tolerance = 1e-6)
    steps <- antitrust::checkEquilibrium(path)
    expect_setequal(steps$stage, c("pre", "step_1", "step_2"))
    expect_true(all(steps$status == "pass"))
    expect_true(all(antitrust::checkEquilibrium(
      antitrust::final_result(path@sims[[1L]][[1L]]))$status == "pass"))
  }
})

test_that("incompatible custom policies identify the failed draw and reason", {
  changes <- list(
    antitrust::counterfactual(bargaining = c(.2, .3, .4)),
    antitrust::counterfactual(bargaining = rep(1, 3)),
    antitrust::counterfactual(quality = c(a = .1)),
    antitrust::counterfactual(entry = antitrust::entrant("new", 1, 1))
  )
  reasons <- c("common bargaining power", "common bargaining power", "quality", "entry")
  for (params in bargaining_draws()) {
    fit <- bayes_specify(params, smooth_market())
    for (i in seq_along(changes)) {
      expect_warning(out <- simulate(fit, changes[[i]], mc.cores = 1L), "simulations failed")
      d <- simulation_diagnostics(out)$draws
      expect_false(d$success)
      expect_identical(d$stage, "scenario_construction")
      expect_match(d$reason, reasons[i])
    }
  }
})

test_that("an exit drops the product from subsequent conduct checks", {
  for (params in bargaining_draws()) {
    fit <- bayes_specify(params, smooth_market())
    exit <- antitrust::counterfactual(exit = "b")
    path <- simulate(fit, antitrust::add_step(exit, bargaining = rep(.4, 3)),
                     mc.cores = 1L)
    last <- antitrust::final_result(path@sims[[1L]][[1L]])
    checks <- antitrust::checkEquilibrium(last)
    expect_true(all(checks$status == "pass"))
    expect_setequal(checks$product, c("a", "c"))
    expect_true(is.na(antitrust::calcMargins(last, pre = TRUE)[2L]))
  }
})

test_that("preflight identifies posterior conduct restrictions before solving", {
  for (params in bargaining_draws()) {
    fit <- bayes_specify(params, smooth_market())
    caps <- antitrust::model_capabilities(fit)
    expect_identical(caps$status[caps$operation == "quality"], "unavailable")
    expect_identical(caps$status[caps$operation == "bargaining"], "conditional")
    expect_error(antitrust::validate_counterfactual(fit,
      antitrust::counterfactual(quality = c(a = .02))), "quality")
    expect_error(antitrust::validate_counterfactual(fit,
      antitrust::counterfactual(bargaining = c(.2, .3, .4))), "common bargaining power")
  }
})
