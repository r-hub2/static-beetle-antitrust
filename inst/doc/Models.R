## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(antitrust)

## ----blp----------------------------------------------------------------------
blp_prices <- c(1.5, 2, 2.6)
blp_owners <- c("A", "A", "B")
draws <- c(-1.5, -.5, .5, 1.5)
weights <- c(.10, .20, .30, .40)
benchmark <- specify(
  "blp", "bertrand", prices = blp_prices, ownerPre = blp_owners,
  parameters = list(alphaMean = -5, sigma = .8, meanval = c(8.5, 8.15, 7.85)),
  integration = "provided", draws = draws, integrationWeights = weights
)
blp_shares <- calcShares(benchmark)
blp <- calibrate(
  "blp", "bertrand", prices = blp_prices, shares = blp_shares,
  margins = calcMargins(benchmark), ownerPre = blp_owners, s0 = 1 - sum(blp_shares),
  integration = "provided", draws = draws, integrationWeights = weights
)
unlist(coef(blp)[c("alphaMean", "sigma")])
profileBLP(blp, c(0, .4, .8, 1.2))

## ----conduct------------------------------------------------------------------
prices <- c(2, 2.2, 2.5)
shares <- c(.35, .25, .20)
margins <- c(.40, NA, NA)
owners <- c("A", "B", "C")
fit_b <- calibrate("logit", "bertrand", prices = prices, shares = shares,
                   margins = margins, ownerPre = owners, insideSize = 100)
fit_c <- calibrate("logit", "cournot", prices = prices, shares = shares,
                   margins = margins, ownerPre = owners, insideSize = 100)
fit_m <- calibrate("logit", "moncom", prices = prices, shares = shares,
                   margins = margins, ownerPre = owners, insideSize = 100)

rbind(observed = shares, Bertrand = calcShares(fit_b),
      Cournot = calcShares(fit_c), Atomistic = calcShares(fit_m))
data.frame(
  conduct = c("Bertrand", "Cournot", "Atomistic"),
  margin_1_pct = 100 * c(calcMargins(fit_b)[[1]], calcMargins(fit_c)[[1]],
                         calcMargins(fit_m)[[1]]),
  alpha = c(coef(fit_b)$alpha, coef(fit_c)$alpha, coef(fit_m)$alpha),
  cost_2 = c(calcMC(fit_b)[[2]], calcMC(fit_c)[[2]], calcMC(fit_m)[[2]])
)

## ----conduct-merger-----------------------------------------------------------
proposal <- counterfactual(ownership = c("A", "A", "C"))
merger_b <- simulate(fit_b, proposal)
merger_c <- simulate(fit_c, proposal)
merger_m <- simulate(fit_m, proposal)
rbind(Bertrand = 100 * calcPriceDelta(merger_b),
      Cournot = 100 * calcPriceDelta(merger_c),
      Atomistic = 100 * calcPriceDelta(merger_m))
100 * c(
  Bertrand = calcPriceDelta(merger_b, market = TRUE, index = "laspeyres"),
  Cournot = calcPriceDelta(merger_c, market = TRUE, index = "laspeyres"),
  Atomistic = calcPriceDelta(merger_m, market = TRUE, index = "laspeyres")
)

## ----conduct-routes-----------------------------------------------------------
cournot_translation <- respecify(fit_b, conduct = "cournot")
translated_merger <- simulate(cournot_translation, proposal)
100 * c(calibrated = calcPriceDelta(merger_c)[[1]],
        translated = calcPriceDelta(translated_merger)[[1]])

## ----auction-outcomes---------------------------------------------------------
auction_fit <- calibrate("logit", "auction2nd", prices = prices, shares = shares,
                         margins = prices * margins, ownerPre = owners, insideSize = 100)
auction_result <- simulate(auction_fit, proposal)
data.frame(
  win_probability = calcShares(auction_result, FALSE, revenue = FALSE),
  conditional_price_pre = calcPrices(auction_result, TRUE, exAnte = FALSE),
  conditional_price_post = calcPrices(auction_result, FALSE, exAnte = FALSE),
  expected_payment_post = calcPrices(auction_result, FALSE, exAnte = TRUE)
)

## ----registry, echo=FALSE-----------------------------------------------------
models <- supportedModels()
knitr::kable(models[c("demand", "conduct", "variant", "class", "calibrate",
                      "specify", "simulate")], row.names = FALSE)

