## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----merger-------------------------------------------------------------------
library(antitrust)
prices <- c(2, 2.2, 2.5)
shares <- c(.35, .25, .20)
margins <- c(.40, .35, .30)
owners <- c("A", "B", "C")
products <- c("Prod1", "Prod2", "Prod3")
merged_owners <- c("A", "A", "C")
fit <- calibrate(
  "logit", "bertrand", prices = prices, shares = shares,
  margins = margins, ownerPre = owners, insideSize = 100
)
merger <- counterfactual(ownership = c(Prod2 = "A"), label = "Merger")
merged <- simulate(fit, merger)
data.frame(before = calcPrices(fit),
           after = calcPrices(merged, preMerger = FALSE),
           proportional_change = calcPriceDelta(merged))

## ----calibration-fit----------------------------------------------------------
fitted_margins <- calcMargins(fit)
coef(fit)
data.frame(product = products, marginal_cost = calcMC(fit),
           observed_margin = margins, fitted_margin = fitted_margins,
           difference_pp = 100 * (fitted_margins - margins))

## ----substitution-------------------------------------------------------------
# Elasticities: rows are quantities that respond, columns are prices that change.
round(elast(fit), 2)
# Diversion: rows are the products losing sales, columns are their destinations.
quantity_diversion <- diversion(fit, revenue = FALSE)
round(quantity_diversion, 2)
cbind(quantity_pre = calcQuantities(merged),
      quantity_post = calcQuantities(merged, preMerger = FALSE),
      revenue_pre = calcRevenues(merged),
      revenue_post = calcRevenues(merged, preMerger = FALSE))

## ----efficiency---------------------------------------------------------------
efficient_merger <- simulate(fit, counterfactual(
  ownership = merged_owners, costs = c(0, -.10, 0)
))
data.frame(merger = calcPrices(merged, preMerger = FALSE),
           merger_with_efficiency = calcPrices(efficient_merger, preMerger = FALSE))

## ----welfare------------------------------------------------------------------
consumer_compensation <- c(merger = CV(merged), with_saving = CV(efficient_merger))
baseline_surplus <- sum(calcProducerSurplus(fit))
producer_surplus_change <- c(
  merger = sum(calcProducerSurplus(merged, preMerger = FALSE)) - baseline_surplus,
  with_saving = sum(calcProducerSurplus(efficient_merger, preMerger = FALSE)) - baseline_surplus
)
rbind(consumer_compensation, producer_surplus_change,
      total_surplus_change = producer_surplus_change - consumer_compensation)

## ----price-pressure-----------------------------------------------------------
upp(merged)
cmcr(merged, rel = "cost")

## ----hmt----------------------------------------------------------------------
coalition <- 1:2
100 * calcPriceDeltaHypoMon(merged, prodIndex = coalition)
c(`2023` = HypoMonTest(merged, prodIndex = coalition, hmg = "2023"),
  `2010` = HypoMonTest(merged, prodIndex = coalition, hmg = "2010"))

## ----efficiency-figure, fig.width=6.4, fig.height=3.7, fig.alt="Merger price changes as the marginal cost saving for product 2 grows. Product 2's price change falls more quickly than the other products' changes."----
savings <- c(0, 10, 25)
larger_saving <- simulate(fit, counterfactual(
  ownership = merged_owners, costs = c(Prod2 = -.25)
))
price_effects <- 100 * rbind(calcPriceDelta(merged),
                             calcPriceDelta(efficient_merger),
                             calcPriceDelta(larger_saving))
palette <- c("#245b87", "#a43c37", "#437745")
matplot(savings, price_effects, type = "b", pch = c(16, 17, 15), lwd = 2, lty = 1:3,
        col = palette, xlab = "Product 2 marginal cost saving (%)",
        ylim = c(min(0, price_effects), 1.27 * max(price_effects)),
        ylab = "Price change from fitted baseline (%)", xaxt = "n")
axis(1, at = savings)
abline(h = 0, col = "grey65")
legend("top", inset = .01, legend = products, col = palette, lty = 1:3, lwd = 2,
       pch = c(16, 17, 15), bty = "n", horiz = TRUE)

## ----welfare-figure, fig.width=6.4, fig.height=3.5, fig.alt="Consumer compensation falls as the marginal cost saving for product 2 increases."----
compensation <- c(CV(merged), CV(efficient_merger), CV(larger_saving))
plot(savings, compensation, type = "b", pch = 16, lwd = 2,
     col = "#245b87", xlab = "Product 2 marginal cost saving (%)",
     ylim = range(0, compensation),
     ylab = "Compensation (currency units)", xaxt = "n")
axis(1, at = savings)
abline(h = 0, col = "grey65")

## ----products-----------------------------------------------------------------
exit_result <- simulate(fit, counterfactual(exit = "Prod3"))
entrant_result <- simulate(fit, counterfactual(
  entry = entrant("New", meanval = 0, cost = 1)
))
calcPrices(exit_result, preMerger = FALSE)
calcPrices(entrant_result, preMerger = FALSE)

## ----combined-----------------------------------------------------------------
combined <- combine_counterfactuals(
  merger, counterfactual(costs = c(0, -.10, 0))
)
combined_result <- simulate(fit, combined)
calcPrices(combined_result, preMerger = FALSE)

## ----staged-------------------------------------------------------------------
chain <- merger |>
  add_step(costs = c(Prod2 = -.10), label = "Saving") |>
  add_step(entry = entrant("E1", meanval = 0, cost = 1), label = "Entry")
path <- simulate(fit, chain)
summary(path)
calcPrices(path)

## ----calibration-routes-------------------------------------------------------
revised <- update(fit, margins = c(.38, .35, .30))
known <- specify("logit", "bertrand", prices = prices,
                 ownerPre = owners, parameters = coef(fit),
                 insideSize = 100)
c(revised_alpha = coef(revised)$alpha,
  supplied_alpha = coef(known)$alpha)

## ----translation--------------------------------------------------------------
ces_fit <- respecify(fit, demand = "ces", gamma = 2)
summary(ces_fit)$spec$id

## ----market-data--------------------------------------------------------------
mkt_df <- data.frame(
  product = c("Regular", "Light", "Rival"), firm = c("A", "A", "B"),
  units = c(350, 250, 200), price = c(2, 2.2, 2.5),
  margin = c(.40, .35, NA_real_)
)
potential_buyers <- 1000
retail <- with(mkt_df, calibrate("logit", "bertrand", prices = price,
  shares = units / potential_buyers, margins = margin, ownerPre = firm,
  labels = product, insideSize = sum(units)))
calcMargins(retail)

## ----synthetic-observed-------------------------------------------------------
intuition <- synthetic_market(
  demand = "logit", supply = "bertrand", n_firms = 2, n_products = 2,
  shares = c(.2, .1, .15, .25, .3), costs = c(40, 50, 60, 70, 80),
  reference_margin = .2, seed = 7
)
calcPrices(intuition)[5]
summary(intuition)$diagnostics$synthetic[c("share_residual", "foc_residual")]

