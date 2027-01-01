.pipeline_fit <- function(structure, group = c("a", "b", "c")) {
  args <- list(alpha = c(6, 7, 8, 9), s0 = .2, supply_model = 1L,
               structure = structure)
  if (structure != "simultaneous") {
    args$partition_prior <- "ordered_k"
    args$k_support <- 1:2
    args$k_prior <- c(.5, .5)
  }
  market <- bayes_market(
    prices = c(1.1, 1.2, 1.3), quantities = c(40, 30, 20),
    margins = c(.50, .40, .30), group = group, outside_price = 1,
    market_side = "output", insideSize = 90, labels = paste0("p", 1:3))
  bayes_specify(do.call(bayes_params, args), market)
}

test_that("fixed policies keep posterior rows, roles and terminal arrays across workers", {
  workers <- if (.Platform$OS.type == "windows") 1L else 2L
  for (structure in c("simultaneous", "stackelberg", "fringe")) {
    fit <- .pipeline_fit(structure)
    plan <- posterior_policy_draws(fit, n_draws = 3L, seed = 27L)
    for (anchor in c("observed", "latent_quality")) {
      run <- function(cores) simulate(
        fit, c("a", "a", "c"), draw_plan = plan, mc.cores = cores,
        demand_anchoring = anchor)
      one <- run(1L)
      many <- run(workers)
      expect_identical(one@n_valid, c(unit_1 = 3L))
      expect_identical(one@metadata$draw_indices, plan$draw_indices)
      expect_identical(one@metadata$k_cache, plan$k_cache)
      expect_identical(one@metadata$policy_distribution_conditioning, "all_requested_draws")
      expect_equal(one@metadata$price_level_change$unit_1,
                   one@price_post$unit_1 - one@price_pre$unit_1)
      expect_equal(many@price_post, one@price_post)
      expect_equal(many@shares_pre, one@shares_pre)
      expect_identical(many@metadata$draw_indices, one@metadata$draw_indices)
      expect_identical(many@metadata$k_cache, one@metadata$k_cache)
      for (i in seq_along(plan$draw_indices)) {
        model <- one@sims$unit_1[[i]]
        expect_equal(as.numeric(one@price_post$unit_1[i, ]), as.numeric(model@pricePost))
        expect_equal(as.numeric(one@shares_post$unit_1[i, ]),
                     as.numeric(antitrust::calcShares(model, pre = FALSE)))
      }
    }
  }
})

test_that("a simulation seed fixes native role realizations across demand anchors", {
  fit <- .pipeline_fit("stackelberg")
  run <- function(anchor, ...) simulate(
    fit, c("a", "a", "c"), n_draws = 3L, mc.cores = 1L,
    demand_anchoring = anchor, ...)

  for (anchor in c("observed", "latent_quality")) {
    expected <- withr::with_seed(42L, run(anchor))
    seeded <- withr::with_seed(123L, run(anchor, seed = 42L))
    expect_identical(seeded@n_valid, c(unit_1 = 3L))
    expect_identical(seeded@metadata$draw_indices, expected@metadata$draw_indices)
    expect_identical(seeded@metadata$k_cache, expected@metadata$k_cache)
    expect_equal(seeded@price_post, expected@price_post)
  }
})

test_that("partial and reordered ownership merge the intended products on every route", {
  for (structure in c("simultaneous", "stackelberg", "fringe")) {
    fit <- .pipeline_fit(structure)
    plan <- posterior_policy_draws(fit, n_draws = 2L, seed = 27L)
    run <- function(owners) bayes_sim(fit, owners, draw_plan = plan, mc.cores = 1L)
    expected <- run(c("a", "a", "c"))
    expect_equal(expected@n_valid[[1L]], 2L)
    for (change in list(c(p2 = "a"), c(p3 = "c", p2 = "a", p1 = "a"),
                        antitrust::counterfactual(ownership = c(p2 = "a")))) {
      result <- run(change)
      expect_equal(result@price_post, expected@price_post)
      expect_equal(result@sims$unit_1[[1L]]@ownerPost, 1 * outer(
        c("a", "a", "c"), c("a", "a", "c"), "=="), ignore_attr = TRUE)
    }
    for (bad in list(c(p2 = "a", p2 = "b"), c(unknown = "c"),
                     c("a", p1 = "b"), stats::setNames("b", NA_character_))) {
      expect_error(run(bad), "unique product labels")
    }
    for (bad in list(c(p2 = ""), c("a", NA, "c"))) {
      expect_error(run(bad), "non-empty firm IDs")
    }
    fit@market$labels <- c("a", "a", "b")
    expect_error(simulate(fit, c(a = "b"), mc.cores = 1L), "unique product labels")
  }
})

test_that("partial ownership preserves the other product of a repeated firm", {
  fit <- .pipeline_fit("simultaneous", group = c("a", "a", "b"))
  sim <- simulate(fit, c(p2 = "b"), mc.cores = 1L, n_draws = 1L)
  expect_equal(sim@sims$unit_1[[1L]]@ownerPost,
               1 * outer(c("a", "b", "b"), c("a", "b", "b"), "=="),
               ignore_attr = TRUE)
})

test_that("panel ownership follows local product labels across years and row orders", {
  data <- .pipeline_fit("simultaneous")@data
  data$product <- c("p1", "p2", "p3")
  panel <- rbind(data, transform(data[3:1, ], year = "2",
                                market_year_idx = 2L, market_year = "unit_1_2"))
  fit <- methods::new("BayesLogit", stanfit = NULL, data = panel,
    stan_data = structure(list(market_year_idx = rep(1:2, each = 3L)),
                          model_spec_version = .antitrust_bayes_model_spec_version),
    supply_model = 1L, market_side = "output", demand_model = "logit", price_sd = 1,
    metadata = list(structure = "simultaneous", inference = "hmc"))
  testthat::local_mocked_bindings(.posterior_extract = function(...) {
    list(a_market = 6, s0_prob = matrix(c(.2, .2), nrow = 1L))
  }, .package = "antitrustBayes")
  run <- function(value, ...) simulate(fit, value, ..., year = 1:2, mc.cores = 1L,
    labels = panel$product, demand_anchoring = "observed")
  both <- run(c(p1 = "b"))
  expect_equal(unname(both@n_valid), c(1L, 1L))
  expect_equal(both@price_post, run(c("b", "b", "c", "c", "b", "b"))@price_post)
  separate <- run(list(unit_1_1 = c(p1 = "b"), unit_1_2 = c(p3 = "b")))
  expect_equal(separate@price_post, run(c("b", "b", "c", "b", "b", "a"))@price_post)
  expect_error(run(stats::setNames(panel$group, panel$product)), "unique product labels")
  labeled <- run(c(p1 = "b"), mcDelta = c(p1 = -.1), subset = c(p3 = FALSE, p1 = TRUE, p2 = TRUE))
  ordered <- run(c(p1 = "b"), mcDelta = c(-.1, 0, 0, 0, 0, -.1),
                 subset = c(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_equal(unname(labeled@n_valid), c(1L, 1L))
  expect_equal(labeled@price_post, ordered@price_post)
})

test_that("a failed reconstruction preserves its draw position and failure stage", {
  fit <- .pipeline_fit("simultaneous")
  plan <- posterior_policy_draws(fit, n_draws = 3L, seed = 27L)
  original <- antitrustBayes:::build_conduct_object
  testthat::local_mocked_bindings(build_conduct_object = function(params, draw_idx, ...) {
    if (draw_idx == plan$draw_indices[2L]) stop("cannot construct baseline")
    original(params, draw_idx, ...)
  }, .package = "antitrustBayes")
  expect_warning(result <- simulate(fit, c(p2 = "a"), draw_plan = plan, mc.cores = 1L),
                 "1 of 3")
  d <- simulation_diagnostics(result, c(1, 8, 1))
  expect_equal(d$summary$retained_mass, .2)
  expect_equal(d$summary$failed, 1)
  expect_identical(d$draws$draw, plan$draw_indices)
  expect_match(d$draws$reason[2], "cannot construct baseline")
  expect_error(simulation_diagnostics(result, c(1, -1, 1)), "weight")
  chk <- checkEquilibrium(result)
  expect_equal(chk$draw[chk$check == "simulation"], plan$draw_indices[2])
  expect_true(all(is.na(calcPrices(result, FALSE)[[1]][2, ])))
  detail <- result@metadata$failure_details$unit_1[[2L]]
  expect_identical(detail$stage, "baseline_construction")
  expect_identical(detail$draw_index, plan$draw_indices[2L])
  expect_true(all(is.na(result@price_post$unit_1[2L, ])))
  expect_identical(result@metadata$policy_distribution_conditioning, "successful_draws_only")
})

test_that("numeric missing IDs cannot silently create a new firm", {
  fit <- .pipeline_fit("simultaneous")
  expect_error(simulate(fit, c(p2 = NaN), mc.cores = 1L), "non-empty firm IDs")
})

test_that("empty solver returns retain the failing stage and original draw", {
  raw <- .run_simulation_draws(17L, 1L, function(index, pos, context) {
    context$stage <- "post_equilibrium"
    NULL
  })
  expect_match(raw[[1L]]$error, "no result")
  expect_identical(raw[[1L]]$failure_detail$draw_index, 17L)
  expect_identical(raw[[1L]]$failure_detail$stage, "post_equilibrium")
})

test_that("stored equilibria preserve market, draw and pricing stage for each game", {
  for (game in c("simultaneous", "stackelberg", "fringe")) {
    fit <- .pipeline_fit(game)
    expect_error(posterior_diagnostics(fit), "Supplied draws")
    sim <- simulate(fit, c("a", "a", "c"), mc.cores = 1L)
    expect_identical(calcPrices(sim, pre = FALSE), sim@price_post)
    expect_identical(calcPrices(sim, pre = TRUE), sim@price_pre)
    expect_identical(calcPrices(sim), sim@price_pre)
    d <- simulation_diagnostics(sim)
    expect_equal(d$summary$retained_mass, 1)
    checks <- antitrust::checkEquilibrium(sim)
    expect_setequal(unique(checks$stage), c("pre", "post"))
    expect_setequal(unique(checks$draw), d$draws$draw)
    expect_false(any(checks$status == "error"))
    expect_error(checkEquilibrium(sim, tolerance = 0), "tolerance")
    if (game == "simultaneous") {
      sim@sims[[1]][[1]]@pricePost[1] <- 100
      bad <- checkEquilibrium(sim, level = "full")
      expect_true(any(bad$row == 1 & bad$stage == "post" & bad$status == "fail"))
    }
  }
})

test_that("named masks and costs select the same products on every posterior route", {
  for (structure in c("simultaneous", "stackelberg", "fringe")) {
    fit <- .pipeline_fit(structure)
    plan <- posterior_policy_draws(fit, n_draws = 2L, seed = 27L)
    run <- function(...) simulate(fit, ..., draw_plan = plan, mc.cores = 1L)
    keep <- c(p3 = FALSE, p1 = TRUE, p2 = TRUE)
    change <- antitrust::counterfactual(exit = keep, costs = c(p2 = -.03, p1 = -.01))
    expect_identical(antitrust::validate_counterfactual(fit, change), change)
    owners <- c("a", "b", "c")
    positional <- run(owners, subset = c(TRUE, TRUE, FALSE), mcDelta = c(-.01, -.03, 0))
    for (out in list(run(change), run(owners, subset = keep, mcDelta = c(p2 = -.03, p1 = -.01)))) {
      expect_identical(out@metadata$draw_indices, plan$draw_indices)
      expect_equal(out@n_valid[[1L]], 2L)
      expect_equal(out@price_post, positional@price_post)
      for (x in out@sims[[1L]]) {
        expect_identical(unname(x@subset), c(TRUE, TRUE, FALSE))
        expect_equal(unname(x@mcPost[1:2]), unname(x@mcPre[1:2]) * c(.99, .97))
      }
    }
    path <- antitrust::add_step(change, quality = c(p1 = .05))
    expect_identical(antitrust::validate_counterfactual(fit, path), path)
    out <- run(path)
    expect_equal(out@n_valid[[1L]], 2L)
    for (i in seq_along(out@sims[[1L]])) {
      last <- antitrust::final_result(out@sims[[1L]][[i]])
      expect_identical(unname(last@subset), c(TRUE, TRUE, FALSE))
      expect_equal(unname(last@pricePre[1:2]), unname(positional@price_post[[1L]][i, 1:2]))
      expect_equal(unname(last@mcPost[1:2]), unname(positional@sims[[1L]][[i]]@mcPost[1:2]))
    }
    quality <- run(antitrust::counterfactual(quality = c(p1 = .05)))
    expect_equal(quality@n_valid[[1L]], 2L)
  }
})

test_that("Bayesian preflight validates fitted identities without reconstructing draws", {
  for (structure in c("simultaneous", "stackelberg", "fringe")) {
    fit <- .pipeline_fit(structure)
    check <- function(x) antitrust::validate_counterfactual(fit, x)
    caps <- antitrust::model_capabilities(fit)
    expect_identical(caps$status[caps$operation == "entry"],
                     if (structure == "simultaneous") "conditional" else "unavailable")
    for (bad in list(c(p1 = TRUE), c(p1 = TRUE, p1 = TRUE, p2 = FALSE),
                     c(p1 = TRUE, p3 = FALSE, wrong = TRUE), c(TRUE, FALSE, NA),
                     c(p1 = FALSE, p2 = TRUE, TRUE), rep(FALSE, 3))) {
      expect_error(check(antitrust::counterfactual(exit = bad)))
    }
    removed <- antitrust::counterfactual(exit = "p2")
    expect_error(check(antitrust::add_step(removed, costs = c(p2 = .01))), "inactive")
    expect_error(check(antitrust::add_step(removed, ownership = c(p2 = "a"))), "inactive")
    expect_error(check(antitrust::counterfactual(costs = c(wrong = .01))), "unknown")
    expect_error(check(antitrust::counterfactual(tariff = .2)), "tariff")
  }
})

test_that("structural preflight validates ownership axes and follows combined products", {
  fit <- .pipeline_fit("simultaneous")
  check <- function(x) antitrust::validate_counterfactual(fit, x)
  matrix <- diag(3)
  dimnames(matrix) <- list(paste0("p", 1:3), paste0("p", 1:3))
  reordered <- matrix[3:1, c(2, 1, 3)]
  expect_identical(.bayes_ownership_matrix(reordered, paste0("p", 1:3)), matrix)
  for (bad in list(-matrix, matrix * 2, matrix * Inf, matrix[1:2, ], matrix[c(1, 1, 3), ])) {
    expect_error(check(antitrust::counterfactual(ownership = bad)))
  }
  merge <- antitrust::counterfactual(ownership = c(p2 = "a"),
    combine = list(products = c("p1", "p2"), label = "merged"))
  path <- antitrust::add_step(merge, costs = c(merged = -.1))
  expect_identical(check(path), path)
  solved <- simulate(fit, path, n_draws = 2L, seed = 27L, mc.cores = 1L)
  expect_equal(solved@n_valid[[1L]], 2L)
  expect_true(all(is.na(solved@price_post[[1L]][, c("p1", "p2")])))
  expect_true(all(is.finite(solved@price_post[[1L]][, "merged"])))
  expect_error(check(antitrust::add_step(merge, costs = c(p1 = -.1))), "inactive")
  expect_error(check(antitrust::add_step(merge, exit = "missing")), "labels")
  enter <- antitrust::counterfactual(entry = antitrust::entrant("p4", 2, .5),
                                    costs = c(p4 = -.01))
  expect_identical(check(enter), enter)
  expect_error(check(antitrust::add_step(enter, entry = antitrust::entrant("p4", 1, .5))),
               "unique")
})

test_that("native role assignments only select surviving products", {
  for (game in c("stackelberg", "fringe")) {
    fit <- .pipeline_fit(game)
    run <- function(...) simulate(fit, antitrust::counterfactual(...),
                                  n_draws = 2L, seed = 27L, mc.cores = 1L)
    retired <- run(exit = "p1")
    expect_equal(retired@n_valid[[1L]], 2L)
    for (x in retired@sims[[1L]]) {
      roles <- if (game == "stackelberg") x@leadersPost else x@corePost
      expect_false("a" %in% roles)
    }
    policy <- if (game == "stackelberg") antitrust::counterfactual(
      ownership = c(p2 = "a"), exit = "p1", leader = "p1") else antitrust::counterfactual(
      ownership = c(p2 = "a"), exit = "p1", core = "p1")
    expect_error(antitrust::validate_counterfactual(fit, policy), "active")
    role <- function(mask) if (game == "stackelberg") antitrust::counterfactual(
      exit = "p1", leader = mask) else antitrust::counterfactual(exit = "p1", core = mask)
    partial <- role(c(p2 = TRUE))
    expect_error(antitrust::validate_counterfactual(fit, partial), "cover all")
    complete <- role(c(p3 = FALSE, p1 = FALSE, p2 = TRUE))
    expect_identical(antitrust::validate_counterfactual(fit, complete), complete)
  }
})
