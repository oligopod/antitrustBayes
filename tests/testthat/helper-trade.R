# The tariff starts from the draw's fitted pre-policy equilibrium. Native
# roles can still carry a different post state after re-anchoring quality.
.promote_policy_baseline <- function(source) {
  args <- list(object = source, policy = "tariff", tariffPre = 0,
               cost_basis = "effective", margin_basis = "net_revenue")
  if (inherits(source, "CoreFringeLogit") &&
      utils::packageVersion("trade") >= "0.9.1.9024") {
    args$pre <- TRUE
  }
  do.call(trade::as_trade_fit, args)
}
