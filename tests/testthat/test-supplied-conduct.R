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
    explicit <- do.call(bayes_params, c(args, list(use_cutoff = TRUE)))
    expect_equal(out@price_post, run(bayes_specify(explicit, m))@price_post,
                 tolerance = 1e-8)
    expect_error(do.call(bayes_params, c(args, list(use_cutoff = FALSE))),
                 "conflicts")
  }
})
