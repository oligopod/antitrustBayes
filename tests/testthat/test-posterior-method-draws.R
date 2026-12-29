.method_draw_fixture <- function() {
  market <- bayes_market(prices = c(1.1, 1.2, 1.3), quantities = c(40, 30, 20),
    margins = c(.5, .4, .3), group = letters[1:3], outside_price = 1,
    market_side = "output", insideSize = 90)
  fit <- bayes_specify(bayes_params(alpha = 6:14, s0 = .2, supply_model = 1L), market)
  list(fit = fit, plan = posterior_policy_draws(fit, n_draws = 3L, seed = 27L))
}

test_that("posterior methods retain missing first and middle draws by ID", {
  fixture <- .method_draw_fixture()
  sim <- simulate(fixture$fit, c("a", "a", "c"), draw_plan = fixture$plan, mc.cores = 1L)
  ids <- fixture$plan$draw_indices
  expect_true(any(diff(sort(ids)) > 1L))
  model <- sim@sims$unit_1[[3L]]
  broken <- sim@sims$unit_1[[2L]]
  intact_terminal <- .terminal_model
  local_mocked_bindings(.terminal_model = function(result) {
    if (identical(result, broken)) stop("cannot evaluate saved draw")
    intact_terminal(result)
  }, .package = "antitrustBayes")
  sim@sims$unit_1[1L] <- list(NULL)
  sim@failures$unit_1[1L] <- "equilibrium did not converge"
  sim@price_post$unit_1[1L, ] <- NA_real_

  methods <- list(
    elast = elast, diversion = diversion, CV = CV,
    HMT = function(x, ...) HypoMonTest(x, prodIndex = 1:2, ...)
  )
  for (name in names(methods)) {
    fn <- methods[[name]]
    result <- fn(sim, posterior = TRUE)
    expect_identical(attr(result, "draw_indices"), ids, info = name)
    expect_identical(attr(result, "failure_reason"),
                     c("equilibrium did not converge", "cannot evaluate saved draw", NA_character_),
                     info = name)
    expect_equal(attr(result, "n_draws"), 3L, info = name)
    expect_equal(attr(result, "n_valid"), 1L, info = name)
    expect_equal(attr(fn(sim), "n_valid"), 1L, info = name)
    if (name %in% c("elast", "diversion")) {
      expect_identical(dim(result), c(3L, 3L, 3L), info = name)
      expect_true(all(is.na(result[, , 1:2])), info = name)
      expect_equal(result[, , match(ids[3L], attr(result, "draw_indices"))], fn(model),
                   info = name)
    } else {
      expect_equal(length(result), 3L, info = name)
      expect_true(all(is.na(result[1:2])), info = name)
      expect_equal(unname(result[match(ids[3L], attr(result, "draw_indices"))]),
                   unname(fn(model)), info = name)
      if (name == "HMT") expect_type(result, "logical")
    }
    prices <- calcPrices(sim, pre = FALSE)$unit_1
    price_ids <- simulation_diagnostics(sim)$draws$draw
    expect_identical(attr(result, "draw_indices"), price_ids)
    expect_equal(as.numeric(prices[match(ids[3L], price_ids), ]),
                 as.numeric(model@pricePost), info = name)
  }
})

test_that("all missing draws retain matrix and scalar result shapes", {
  fixture <- .method_draw_fixture()
  sim <- simulate(fixture$fit, c("a", "a", "c"), draw_plan = fixture$plan, mc.cores = 1L)
  sim@sims$unit_1[] <- list(NULL)
  for (fn in list(elast, diversion)) {
    result <- fn(sim, posterior = TRUE)
    expect_identical(dim(result), c(3L, 3L, 3L))
    expect_identical(dimnames(result)[1:2], list(letters[1:3], letters[1:3]))
    expect_identical(dimnames(result)[[3L]], as.character(fixture$plan$draw_indices))
    expect_true(all(is.na(result)))
    expect_true(all(is.na(fn(sim)$mean)))
    expect_equal(attr(result, "n_valid"), 0L)
  }
  cv <- CV(sim, posterior = TRUE)
  hmt <- HypoMonTest(sim, prodIndex = 1:2, posterior = TRUE)
  expect_length(cv, 3L)
  expect_true(all(is.na(cv)))
  expect_length(hmt, 3L)
  expect_true(all(is.na(hmt)))
  expect_type(hmt, "logical")
  expect_true(all(is.na(CV(sim))))
  expect_true(is.na(HypoMonTest(sim, prodIndex = 1:2)))
})

test_that("entry and exit preserve the correct pre- and post-policy matrix identities", {
  fixture <- .method_draw_fixture()
  policies <- list(
    antitrust::counterfactual(entry = antitrust::entrant("d", meanval = 0, cost = .8)),
    antitrust::counterfactual(exit = "b")
  )
  for (i in seq_along(policies)) {
    policy <- policies[[i]]
    sim <- simulate(fixture$fit, policy, draw_plan = fixture$plan, mc.cores = 1L)
    sim@sims$unit_1[2L] <- list(NULL)
    for (fn in list(elast, diversion)) {
      before <- fn(sim, pre = TRUE, posterior = TRUE)
      after <- fn(sim, pre = FALSE, posterior = TRUE)
      expect_identical(rownames(before), letters[1:3])
      expected_post <- list(letters[1:4], letters[1:3])[[i]]
      expect_identical(rownames(after), expected_post)
      expect_true(all(rownames(after) %in% colnames(calcPrices(sim, FALSE)$unit_1)))
      if (i == 2L) expect_true(all(is.na(after["b", , ])))
      expect_identical(dimnames(after)[[3L]], as.character(fixture$plan$draw_indices))
      expect_true(all(is.na(after[, , 2L])))
      expect_equal(attr(after, "n_valid"), 2L)
    }
  }
})

test_that("partially overlapping posterior matrix lineups match by product label", {
  fixture <- .method_draw_fixture()
  enter <- simulate(fixture$fit, antitrust::counterfactual(
    entry = antitrust::entrant("d", meanval = 0, cost = .8)),
    draw_plan = fixture$plan, mc.cores = 1L)
  exit <- simulate(fixture$fit, antitrust::counterfactual(exit = "b"),
    draw_plan = fixture$plan, mc.cores = 1L)
  model <- exit@sims$unit_1[[2L]]
  enter@sims$unit_1[[2L]] <- model
  result <- elast(enter, pre = FALSE, posterior = TRUE)
  expect_identical(rownames(result), letters[1:4])
  expect_true(all(is.na(result[c("b", "d"), , 2L])))
  expect_equal(result[c("a", "c"), c("a", "c"), 2L],
               elast(model, pre = FALSE)[c("a", "c"), c("a", "c")])
  expect_equal(attr(result, "n_valid"), 3L)
})

test_that("model averaging retains source model and posterior draw identity", {
  fixture <- .method_draw_fixture()
  one <- simulate(fixture$fit, c("a", "a", "c"), draw_plan = fixture$plan, mc.cores = 1L)
  two <- simulate(fixture$fit, c("a", "b", "b"), draw_plan = fixture$plan, mc.cores = 1L)
  pooled <- bayes_avg(list(one, two), c(.5, .5), n_draws = 6L)
  result <- CV(pooled, posterior = TRUE)
  sources <- simulation_diagnostics(pooled)$draws
  expect_identical(attr(result, "draw_indices"), sources$draw)
  expect_identical(attr(result, "model_index"), sources$model_index)
  expect_equal(as.numeric(result), vapply(seq_len(nrow(sources)), function(i) {
    original <- list(one, two)[[sources$model_index[[i]]]]
    position <- match(sources$draw[[i]], fixture$plan$draw_indices)
    CV(original@sims$unit_1[[position]])
  }, numeric(1)))
})

test_that("all failed draws preserve the separate pre- and post-policy lineups", {
  fixture <- .method_draw_fixture()
  entrant <- antitrust::entrant("d", meanval = 0, cost = .8)
  policies <- list(
    list(cf = antitrust::counterfactual(entry = entrant),
         pre = c("a", "b", "c"), post = c("a", "b", "c", "d")),
    list(cf = antitrust::counterfactual(exit = "b"),
         pre = c("a", "b", "c"), post = c("a", "b", "c")),
    list(cf = antitrust::add_step(antitrust::counterfactual(entry = entrant), exit = "c"),
         pre = c("a", "b", "c", "d"), post = c("a", "b", "c", "d"))
  )
  check <- function(sim, policy) {
    for (method in list(elast, diversion)) {
      for (pre in c(TRUE, FALSE)) {
        labels <- if (pre) policy$pre else policy$post
        result <- method(sim, pre = pre, posterior = TRUE)
        expect_identical(dimnames(result), list(labels, labels, as.character(fixture$plan$draw_indices)))
        expect_true(all(is.na(result)))
        expect_identical(attr(result, "n_valid"), 0L)
      }
    }
  }

  for (policy in policies) {
    sim <- simulate(fixture$fit, policy$cf, draw_plan = fixture$plan, mc.cores = 1L)
    sim@sims$unit_1[] <- list(NULL)
    check(sim, policy)
  }

  expect_warning(invalid <- simulate(fixture$fit, policies[[1L]]$cf,
    draw_plan = fixture$plan, mc.cores = 1L, solver = "not-a-solver"), "3 of 3")
  check(invalid, policies[[1L]])
  expect_identical(colnames(invalid@price_post$unit_1), policies[[1L]]$post)

  local({
    local_mocked_bindings(.result_values = function(...) stop("assembly failed"),
                          .package = "antitrustBayes")
    expect_warning(failed <- simulate(fixture$fit, policies[[1L]]$cf,
      draw_plan = fixture$plan, mc.cores = 1L), "3 of 3")
    check(failed, policies[[1L]])
    expect_identical(colnames(failed@price_post$unit_1), policies[[1L]]$post)
  })

  local_mocked_bindings(build_conduct_object = function(...) stop("no structural fit"),
                        .package = "antitrustBayes")
  for (policy in policies) {
    expect_warning(failed <- simulate(fixture$fit, policy$cf,
      draw_plan = fixture$plan, mc.cores = 1L), "3 of 3")
    check(failed, policy)
    expect_true(all(policy$post %in% colnames(calcPrices(failed, FALSE)$unit_1)))
  }
  combine <- antitrust::counterfactual(ownership = c("a", "a", "c"), combine = TRUE)
  expect_warning(unknown <- simulate(fixture$fit, combine,
    draw_plan = fixture$plan, mc.cores = 1L), "3 of 3")
  expect_identical(dim(elast(unknown, pre = FALSE, posterior = TRUE)), c(0L, 0L, 3L))
  expect_identical(dim(elast(unknown, pre = FALSE)$mean), c(0L, 0L))
})
