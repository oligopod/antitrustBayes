test_that("bayes_est preserves demand units and distinguishes smooth from ordered fringe", {
  captured <- NULL
  local_mocked_bindings(.run_estimation_backend = function(stan_kernel, stan_data, ...) {
    captured <<- list(kernel = stan_kernel, data = stan_data)
    stop("reached estimation backend")
  })

  p <- c(2, 3, 5)
  q <- c(10, 8, 3)
  for (demand in c("logit", "ces")) {
    for (ordered in c(FALSE, TRUE)) {
      # The legacy cutoff flag and an explicit fringe specification have
      # different default partition priors.
      args <- if (ordered) list(structure = "fringe", k_support = 1:2) else
        list(use_cutoff = TRUE)
      if (demand == "logit") args$price_standardization <- list(center = 1, scale = 4)
      expect_error(do.call(bayes_est, c(args, list(
        prices = p, quantities = q, margins = rep(.2, 3), market = rep("m", 3),
        group = letters[1:3], demand_model = demand, market_side = "output"
      ))), "reached estimation backend")

      d <- captured$data
      expect_identical(attr(d, "partition_prior"), if (ordered) "ordered_k" else "cutoff")
      expected <- if (!ordered) {
        paste0(demand, "_supply_relative_panel")
      } else if (demand == "logit") {
        "logit_ordered_panel"
      } else {
        "ces_stackelberg_relative_panel"
      }
      expect_identical(captured$kernel, expected)
      if (demand == "logit") {
        expect_equal(as.numeric(d$price_std), (p - 1) / 4)
        expect_equal(as.numeric(d$firm_shareIn), q / sum(q))
      } else {
        expect_equal(as.numeric(d$log_price_std), as.numeric(scale(log(p))))
        expect_equal(as.numeric(d$firm_revShare), p * q / sum(p * q))
      }
    }
  }
})
