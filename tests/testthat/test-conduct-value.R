test_that("learning a class, game and strategic count gives nested gains", {
  sims <- list(MC = c(0, 0), B = c(2, 4), BF = c(3, 3, 7, 7))
  weights <- c(B = .25, BF = .25, MC = .5)
  groups <- c(BF = "price", MC = "independent", B = "price")
  value <- conduct_value(sims, weights, groups, k = list(BF = c(1, 1, 2, 2)))
  # The class means are 0 and 4. The two price games have means 3 and 5.
  expect_equal(value$mean, 2)
  expect_equal(value$total, 5.75)
  expect_equal(value$game, 4.5)
  expect_equal(value$within, 1.25)
  expect_equal(value$summary$incremental, c(4, .5, 1))
  expect_equal(value$summary$resolved, c(4, 4.5, 5.5))
  expect_equal(value$summary$fraction, c(4, 4.5, 5.5) / 5.75)
  expect_equal(value$class_over_game, 4 / 4.5)
  expect_equal(value$residual, .25)
  expect_equal(sum(value$summary$incremental) + value$residual, value$total)
  simple <- conduct_value(rev(sims), weights, groups)
  expect_equal(simple$class, value$class)
  expect_equal(simple$game_in_class, value$game_in_class)
  expect_true(is.na(simple$k_in_game))
  expect_equal(simple$residual, value$within)
})

test_that("partition gains preserve draw identity, joint weights and model mass", {
  sims <- list(A = c(1, NA, 5), B = c(8, 10), C = NA_real_)
  weights <- c(A = .75, B = .25, C = 0)
  groups <- c(A = "one", B = "one", C = "two")
  k <- list(B = c(0, 1), A = c(0, NA, 1))
  dw <- list(A = c(1, 4, 3), B = c(1, 1), C = 1)
  value <- conduct_value(sims, weights, groups, k, draw_weights = dw)
  # A keeps half its mass, then its conditional weights become 1/4 and 3/4.
  expect_equal(value$excluded_mass, .375)
  expect_equal(value$mean, .75 * 4 + .25 * 9)
  expect_equal(value$class, 0)
  expect_equal(value$game, .75 * .25 * (9 - 4)^2)
  expect_equal(value$k_in_game, .75 * 3 + .25 * 1)
  expect_equal(value$residual, 0)
  expect_equal(nrow(value$classes), 1L)
  expect_error(conduct_value(sims, c(.5, .25, .25), groups), "valid")
})

test_that("zero variance, ambiguous classes and invalid k are explicit", {
  sims <- list(X = c(3, 3), Y = 3)
  w <- c(.2, .8)
  g <- c(X = "a", Y = "b")
  v <- conduct_value(sims, w, g)
  expect_equal(v$total, 0)
  expect_true(is.na(v$class_over_game))
  expect_true(all(is.na(v$summary$fraction)))
  expect_error(conduct_value(unname(sims), w, g), "model names")
  expect_error(conduct_value(sims, w, unname(g)), "groups")
  expect_error(conduct_value(sims, w, c(g, X = "a")), "groups")
  expect_error(conduct_value(sims, w, c(X = "a", Y = "")), "groups")
  expect_error(conduct_value(sims, w, g, k = list(Z = 1L)), "model name")
  expect_error(conduct_value(sims, w, g, k = list(X = 1)), "original draw")
  expect_error(conduct_value(sims, w, g, k = list(X = c(.5, 1))), "integer")
  expect_error(conduct_value(sims, w, g, k = list(X = c(NA, 1))), "integer")
  expect_error(conduct_value(sims, w, g, k = TRUE), "BayesSim")
})

test_that("BayesSim role counts use the selected market and draw position", {
  sim <- methods::new("BayesSim", n_draws = 2L, market_ids = c("m_1", "m_2"),
    price_change = list(m_1 = c(0, 4)), call = quote(simulate()),
    metadata = list(k_cache = list(c(m_1 = 1L, m_2 = 2L), c(m_1 = 2L, m_2 = 2L))))
  ordinary <- sim
  ordinary@metadata <- list()
  ordinary@price_change$m_1 <- c(1, 1)
  f <- function(id) conduct_value(list(B = ordinary, BF = sim), c(.5, .5),
    c(B = "price", BF = "price"), k = TRUE, market_id = id,
    statistic = function(s) s@price_change$m_1)
  expect_equal(f("m_1")$k_in_game, 2)
  expect_equal(f("m_2")$k_in_game, 0)
  expect_error(f(NULL), "market_id")
  sim@metadata$k_cache[[1L]] <- c(wrong = 1L)
  expect_error(f("m_1"), "unique ordered-k")
})

test_that("a single-year role plan uses the original market key", {
  s <- methods::new("BayesSim", n_draws = 2L, market_ids = "city_a_1960",
    call = quote(simulate()), metadata = list(
      k_market_by_unit = c(city_a_1960 = "city_a"),
      k_cache = list(c(city_a = 1L), c(city_a = 2L))))
  run <- function() conduct_value(list(BF = s), 1, c(BF = "price"),
    k = TRUE, statistic = function(s) c(0, 4))
  expect_equal(run()$k_in_game, 4)
  s@metadata$k_market_by_unit <- NULL
  expect_error(run(), "unique ordered-k")
})

test_that("small probabilities survive within-class averaging", {
  x <- list(A = 1, B = 0)
  w <- c(A = 1e-20, B = 1)
  g <- c(A = "one", B = "one")
  expect_identical(conduct_value(x, w, g)$classes$mean, 1e-20)
  expect_identical(conduct_value(rev(x), w, g)$classes$mean, 1e-20)
})

test_that("resolving strategic interaction accounts for the PNB panel gain", {
  d <- read.csv(system.file("extdata", "pnb-posterior.csv",
                            package = "antitrustBayes", mustWork = TRUE))
  d <- d[d$sample == "supreme_full_panel" & d$model != "BMA", ]
  w <- stats::setNames(d$probability, d$model)
  g <- stats::setNames(ifelse(d$model == "MC", "independent", "strategic"), d$model)
  # Match the published first two moments only. No quantiles are imputed.
  x <- Map(function(m, s) c(m - s, m + s), d$mean_pct, d$sd_pp)
  names(x) <- d$model
  info <- conduct_value(x, rev(w), g)
  expect_equal(100 * info$summary$fraction, c(85.4116953483, 85.6650107800),
               tolerance = 1e-10)
})
