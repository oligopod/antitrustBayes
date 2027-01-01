test_that("the empirical mixture preserves atoms, model weights and original positions", {
  x <- list(A = c(0, 2, NA), B = 8)
  w <- c(B = .25, A = .75)
  dw <- list(B = 1, A = c(1, 2, 3))
  fit <- bayes_mixture(x, w, draw_weights = dw, threshold = 2,
                       probs = c(0, .25, .5, .75, 1))
  expect_equal(fit$draws$weight, c(.25, .5, 0, .25))
  expect_equal(fit$draws$position, c(1L, 2L, 3L, 1L))
  expect_equal(fit$models$weight, c(.75, .25))
  expect_equal(fit$models$n_valid, c(2, 1))
  expect_equal(fit$models$retained_mass, c(.5, 1))
  expect_equal(fit$excluded_mass, .375)
  expect_equal(fit$retained_mass, .625)
  expect_equal(fit$mean, 3)
  expect_equal(fit$variance, 9)
  expect_equal(fit$within, 2 / 3)
  expect_equal(fit$between, 9 - 2 / 3)
  expect_equal(fit$sd, 3)
  expect_equal(unname(fit$quantiles), c(0, 0, 2, 2, 8))
  expect_equal(fit$probability, .25)
  below <- bayes_mixture(rev(x), w, draw_weights = dw, threshold = 2, direction = "below")
  expect_equal(below$probability, .25)
  expect_equal(below$mean, fit$mean)
  expect_equal(below$variance, fit$variance)
})

test_that("small positive weights survive and absent support cannot reweight models", {
  x <- list(A = 0, B = c(NA_real_, 1), C = NA_real_)
  w <- c(A = .99999, B = .00001, C = 0)
  fit <- bayes_mixture(x, w, threshold = 0, probs = 1)
  expect_equal(fit$probability, .00001)
  expect_equal(fit$mean, .00001)
  expect_equal(fit$excluded_mass, .000005)
  expect_equal(unname(fit$quantiles), 1)
  expect_error(bayes_mixture(x, c(.9, 0, .1)), "no valid draw mass")
  expect_error(bayes_mixture(x, w, draw_weights = list(1, c(1, 0), 1)), "no valid draw mass")
  expect_error(bayes_mixture(x, w, draw_weights = list(1, -1, 1)), "draw_weights")
  expect_error(bayes_mixture(x, w, draw_weights = list(1, c(0, 0), 1)), "draw_weights")
  expect_error(bayes_mixture(x, w, draw_weights = list(A = 1, D = c(1, 1), C = 1)), "names")
  expect_error(bayes_mixture(x, c(A = .5, C = .5, D = 0)), "names")
  expect_error(bayes_mixture(x, w, probs = 1.1), "probs")
  expect_error(bayes_mixture(x, w, threshold = NA_real_), "threshold")
  expect_error(bayes_mixture(list(matrix(1)), 1), "numeric draw vector")
})

test_that("BayesSim indices agree with the weighted individual simulation results", {
  m <- bayes_market(prices = c(1.1, 1.2, 1.3), quantities = c(40, 30, 20),
    margins = c(.50, .40, .30), group = letters[1:3], outside_price = 1,
    market_side = "output", insideSize = 90)
  simulate_one <- function(code) {
    f <- bayes_specify(bayes_params(alpha = c(6, 7), s0 = .2, supply_model = code), m)
    simulate(f, c("a", "a", "c"), mc.cores = 1L)
  }
  sims <- list(B = simulate_one(1L), MC = simulate_one(2L))
  w <- c(MC = .25, B = .75)
  for (index in c("paasche", "laspeyres")) {
    fit <- bayes_mixture(sims, w, index = index)
    x <- lapply(sims, function(s) calcPriceDelta(s, index = index, posterior = TRUE))
    expect_true(all(is.finite(unlist(x))))
    expect_equal(fit$mean, .75 * mean(x$B) + .25 * mean(x$MC))
    expect_equal(fit$draws$value, unlist(x, use.names = FALSE))
  }
  fun <- function(s) -calcPriceDelta(s, party = TRUE, posterior = TRUE)
  expect_equal(bayes_mixture(sims, w, statistic = fun)$mean,
               -bayes_mixture(sims, w, party = TRUE)$mean)
  expect_error(bayes_mixture(sims, w, statistic = function(s) 1), "one value per")
  expect_error(bayes_mixture(sims, w, market_id = "unknown"), "common market")
  expect_error(bayes_mixture(sims, w, market = FALSE), "statistic function")
  sims$B@product_labels[[1]] <- rev(sims$B@product_labels[[1]])
  expect_error(bayes_mixture(sims, w), "Product labels")
})

test_that("CDF boundaries and constant outcomes survive floating point arithmetic", {
  fit <- bayes_mixture(list(A = 1:5), 1, draw_weights = list(c(1, 2, 7, 5, 5)))
  expect_equal(unname(fit$quantiles[2]), 3)
  fixed <- bayes_mixture(list(X = c(3, 3), Y = 3), c(.2, .8))
  expect_identical(fixed$variance, 0)
  expect_gte(fixed$excluded_mass, 0)
  tiny <- bayes_mixture(list(A = 1, B = 0), c(A = 1e-20, B = 1))
  expect_identical(tiny$mean, 1e-20)
})

test_that("the seven saved game moments recover each PNB forecast", {
  saved <- read.csv(system.file("extdata", "pnb-posterior.csv",
                                package = "antitrustBayes", mustWork = TRUE))
  expect_equal(length(unique(saved$sample)), 4L)
  for (d in split(saved, saved$sample)) {
    games <- d[d$model != "BMA", ]
    average <- d[d$model == "BMA", ]
    # Two points encode each published mean and variance. They provide no
    # information on the original draws' quantiles or tail probabilities.
    x <- Map(function(m, s) c(m - s, m + s), games$mean_pct, games$sd_pp)
    names(x) <- games$model
    w <- stats::setNames(games$probability, games$model)
    result <- bayes_mixture(x, rev(w))
    expect_equal(result$mean, average$mean_pct, tolerance = 1e-12)
    expect_equal(result$sd, average$sd_pp, tolerance = 1e-12)
  }
})
