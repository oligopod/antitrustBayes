# antitrustBayes

Would a bank merger lower deposit rates? How much does the answer depend on
how banks compete? `antitrustBayes` uses prices, quantities and margins to
estimate demand, compare models of competition and average merger predictions
across models. You can also supply parameters to explore scenarios without
estimating a model.

## Installation

In a fresh session with R 4.1 or later, install from R-universe. Even the
supplied-parameter example requires the R package `cmdstanr` 1.0.0 or later.
Only the estimation example below needs a CmdStan installation.

```r
install.packages("antitrustBayes", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  Stan = "https://stan-dev.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

## Would Philadelphia depositors earn less?

Suppose Philadelphia National Bank (PNB) buys Girard Trust. The merged bank
keeps both deposit accounts and gets no cost savings. Use the 1960 snapshot
of 39 banks and assume Logit demand with rate sensitivity 1 and an outside
share of 1.5%. Change only how banks compete.

```r
library(antitrustBayes)
data(pnb, package = "antitrust")

market <- bayes_market(
  prices = pnb$prices, quantities = pnb$quantities, margins = pnb$margins,
  group = pnb$ownerPre, outside_price = 1, market_side = "input",
  insideSize = attr(pnb, "insideSize"), labels = pnb$bank
)
owner_post <- pnb$ownerPost
scenario <- antitrust::counterfactual(ownership = owner_post)

rate_change <- function(code) {
  params <- bayes_params(alpha = 1, s0 = .015, supply_model = code)
  result <- simulate(bayes_specify(params, market), scenario, mc.cores = 1L)
  index <- calcPriceDelta(result, market = TRUE, index = "paasche")
  stopifnot(index[["n_valid"]] == index[["n_draws"]])
  100 * index[["mean"]]
}
round(vapply(c(Bertrand = 1L, Monopolistic = 2L), rate_change, numeric(1)), 2)
#>     Bertrand Monopolistic
#>        -16.03         0.00
```

- **Bertrand competition.** The merged bank can cut one account’s rate and
  keep business that switches to the other account. The citywide rate index
  falls **16.03%**.
- **Monopolistic competition.** Each account’s rate is set independently.
  Changing ownership alone leaves rates unchanged.

The index compares interest payments for the same postmerger mix of
deposits. A 16% decline turns a 1% rate into 0.84%. These illustrative
predictions differ from the [account quality scenarios](https://oligopod.github.io/antitrust/reference/pnb.html),
which use a different outside share and fit the rate sensitivity.

[Run the PNB example](vignettes/pnb-merger.Rmd) · [Distinguish models using margins](vignettes/supply-and-demand.Rmd)

## Which model fits the evidence?

Charles Taragin’s working paper [Conduct Learning, Limited Evidence, and the
Effects of Mergers and Tariffs](https://github.com/luciu5/mergerBayes/tree/ca3820039e63121473316b6f3a4e53a4d5263657)
combines demand shocks and measurement error in one residual and anchors
simulations to observed shares. New Gaussian fits separate demand shocks from measurement error
and default to a baseline based on estimated quality. Changing the residual
model requires a new fit. To follow the paper’s choices on the example
data, first [set up CmdStan](https://mc-stan.org/cmdstanr/) 2.37.0 or later
and a C++ toolchain.

```r
estimated_fit <- bayes_est(
  prices = pnb$prices, quantities = pnb$quantities, margins = pnb$margins,
  market = rep("pnb", nrow(pnb)), group = pnb$ownerPre,
  supply_model = "bertrand", market_side = "input",
  share_basis = "relative", share_residual_model = "combined",
  prior_manifest = "baseline"
)
summary(estimated_fit)
posterior_diagnostics(estimated_fit)$chains
```

Check sampling diagnostics before simulating. Use
`demand_anchoring = "observed"` in `simulate()` for the paper’s baseline.
Inspect failed simulations before averaging predictions across models.
For marginal likelihoods, `bayes_compare()` uses CmdStanR’s model methods
on CmdStan fits. Install `Rcpp` before that bridge-sampling step.

[From estimates to a merger forecast](vignettes/posterior-workflow.Rmd) · [What additional banking records reveal](vignettes/information-sets.Rmd)

## When would a rate cut warrant a challenge?

[merger_decision()](https://oligopod.github.io/antitrustBayes/reference/merger_decision.html)
weighs the costs of challenging a harmless merger and clearing a harmful one.
[decision_regret()](https://oligopod.github.io/antitrustBayes/reference/decision_regret.html)
compares that choice with what you would do if the true effect were known.
Both functions take harm in the units you choose. For a depositor, a
fall from 1% to 0.84% is a 16% relative decline and a loss of 16 basis
points. Reverse the sign of each rate change and express the threshold in the same units.

## Check the results

The guides identify which examples use supplied parameters and which
read stored estimates. The [replication guide](doc/replication.md)
explains how to verify the saved results without sampling.

[Estimation reference](doc/estimation_reference.md) · [Validation evidence](doc/README.md) · [Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/antitrustBayes/issues/new?template=bug_report.yml)
