# A single saved policy effect per model isolates allocation from resampling.
alignment_sim <- function(effect) {
  pre <- list(m = matrix(1, 1L, 1L))
  share <- list(m = matrix(.5, 1L, 1L))
  methods::new("BayesSim", market_ids = "m", product_labels = list(m = "bank"),
    sims = list(m = list(effect)), price_pre = pre, price_post = list(m = pre$m + effect),
    price_change = list(m = matrix(effect)), shares_pre = share, shares_post = share,
    n_draws = 1L, n_valid = c(m = 1L), failures = list(m = NA_character_),
    call = call("simulate"))
}

test_that("bayes_avg binds probabilities to model names before allocating draws", {
  sims <- list(B = alignment_sim(-.20), MC = alignment_sim(0))
  comp <- data.frame(model = c("MC", "B"), post_prob = c(.75, .25))
  w <- bayes_weights(comp)
  for (s in list(sims, rev(sims))) {
    avg <- bayes_avg(s, w, n_draws = 4L)
    expect_equal(mean(avg@price_change$m), -.05)
    expect_equal(avg@metadata$weights, w[names(s)])
    expect_equal(unname(avg@metadata$source_attrition$B$weight), .25)
  }
  sims$MC@sims$m <- list(NULL)
  expect_error(bayes_avg(sims, c(MC = 1, B = 0), 4L), "no draw that is valid")
  expect_equal(mean(bayes_avg(sims, c(MC = 0, B = 1), 4L)@price_change$m), -.20)
})

test_that("bayes_avg retains positional weights for unnamed inputs", {
  sims <- list(B = alignment_sim(-.20), MC = alignment_sim(0))
  w <- c(MC = 1, B = 0)
  expect_equal(mean(bayes_avg(unname(sims), w, 4L)@price_change$m), -.20)
  expect_equal(mean(bayes_avg(sims, unname(w), 4L)@price_change$m), -.20)
})

test_that("bayes_avg rejects ambiguous and mismatched model identifiers", {
  sims <- list(B = alignment_sim(-.20), MC = alignment_sim(0))
  w <- c(B = .25, MC = .75)
  for (bad in list(c("B", "B"), c("B", ""), c("B", NA_character_), c("B", " "))) {
    expect_error(bayes_avg(stats::setNames(sims, bad), w), "unique, non-empty")
    expect_error(bayes_avg(sims, stats::setNames(w, bad)), "unique, non-empty")
  }
  expect_error(bayes_avg(sims, c(C = 0, B = 1)), "exactly match")
  expect_error(bayes_avg(sims, matrix(w, ncol = 1L)), "vector")
})
