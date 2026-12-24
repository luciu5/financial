# financial

How does a firm's debt affect its pricing after a merger? When two banks
merge, how much of the change in loan and deposit rates comes from pooling
liquidity?

`financial` extends [antitrust](https://github.com/oligopod/antitrust) with two
models for merger counterfactuals. The first links prices to default risk
under limited liability. The second separates the effects of common ownership
from those of sharing liquidity across banks.

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/financial/issues/new?template=bug_report.yml)

## Installation

In a fresh R session, install from [R-universe](https://oligopod.r-universe.dev/packages).

```r
install.packages("financial", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

For GitHub development builds, use the [shared installer](https://github.com/oligopod/ioverse).
It builds guides with Pandoc by default. Set `build_vignettes = FALSE` to skip them.

```r
source("https://raw.githubusercontent.com/oligopod/ioverse/main/tools/install_ioverse.R")
install_ioverse("financial")
```

```r
library(financial)
financial::supportedModels()
```

These deterministic examples require no CmdStan installation or Bayesian fit.
`bank_fit()` accepts named point estimates or a matrix/data.frame of draws;
`posterior` is needed only to ingest its draw objects or CmdStanR objects directly.

### Task guides

- [Debt, default risk, and one merger](vignettes/debt-default-merger.Rmd): product/firm payment units, prices and default/survival comparisons.
- [Bank merger rates and liquidity pooling](vignettes/bank-liquidity-merger.Rmd): supplied point estimates, loan/deposit rates and the competition/pooling decomposition.

These are independent starting points. The source guides are readable without Pandoc. Source
bundles built with vignettes also provide `browseVignettes("financial")`.

### A valid single-market debt merger

Here three independent single-product firms each owe 0.5, and owner `"1"` acquires
product B while taking on both obligations.

```r
fit <- antitrust::calibrate_model(financial::model_spec("debt"),
  prices = c(10, 10, 10), shares = c(.3, .3, .4),
  margins = c(.5, .5, .5),
  productID = c("A", "B", "C"), ownerPre = c("1", "2", "3"),
  debtPre = c(.5, .5, .5), mktSize = 1, density = "beta"
)
debt <- antitrust::simulate(fit, ownerPost = c(C = "3", A = "1", B = "1"))
antitrust::checkEquilibrium(debt)
financial_results(debt)$prices
financial_results(debt)$uncertainty_delta
```

The calibration uses pre-merger ownership as the baseline. Each call to
`simulate()` can compare another ownership or payment scenario with that baseline.
Give products stable IDs and name each vector by product ID, in any order.
For IDs shared by several markets, use an `updates` data frame with one row
per `productID` and `marketID` pair as shown in the debt guide. Unnamed
vectors still use fitted row order.

### A bank merger from point estimates

The bank family has separate loan/deposit pricing and liquidity equations.
Supply structural point estimates and observed bank-market inputs; no estimation
is performed by the following example. Explicit total assets determine the
asset-weighted pooling rule.

```r
bank_id <- rep(c("A", "B", "C"), each = 2)
data <- list(
  bank_id = bank_id, market_id = rep(c("m1", "m2"), 3),
  s_cond_L = c(.4, .3, .35, .4, .25, .3),
  s_cond_D = c(.3, .35, .4, .3, .3, .35),
  market_size_L = rep(100, 6), market_size_D = rep(120, 6),
  r_L = rep(.05, 6), r_D = rep(.02, 6), r_f = rep(.03, 6),
  W_L = matrix(0, 6, 0), W_D = matrix(0, 6, 0),
  H_out_L = matrix(1, 6, 1), H_out_D = matrix(1, 6, 1),
  out_iv_L = rep(0, 6), out_iv_D = rep(0, 6),
  market_state_region_id = rep(1L, 6), group_id = bank_id,
  Z_psi = matrix(0, 3, 1),
  liquidity_pressure = c(A = 5, B = 4, C = 6),
  liquid_assets = c(A = 5, B = 4, C = 6), assets = c(A = 150, B = 120, C = 180)
)
parameters <- c(
  alpha_bar_L = log(3), alpha_bar_D = log(3),
  sigma_alpha_state_L = 0, sigma_alpha_state_D = 0,
  `alpha_state_raw_L[1]` = 0, `alpha_state_raw_D[1]` = 0,
  `theta_out_L[1]` = 0, `theta_out_D[1]` = 0,
  alpha_out_L = -1.7, alpha_out_D = -1.7,
  log_phi_bar_L = log(15), log_phi_bar_D = log(15), gamma_kappa = 0
)
bank <- antitrust::specify_model(financial::model_spec("bank"),
                                 parameters = parameters, data = data)
merger <- simulate(bank, ownerPost = c(A = "AB", B = "AB", C = "C"))
antitrust::checkEquilibrium(merger)
tables <- financial::financial_results(merger)$draws
tables$rates
tables$comparison
```

The `Instrument` column of `tables$rates` identifies Loans and Deposits independently
of the product labels. `compare(merger, outcomes = "price")` reports each market separately.
The counterfactual reports competition-only and pooled-liquidity rates, plus
their difference. See `?bank_fit` and `?simulate` for the input and output
contracts. The independent bank economic tests verify ownership-adjusted FOCs;
finite prices alone are not an equilibrium certificate.

## Model notes and contributor checks

With a fixed outside-share law, `debt_fit()` can fit one or two markets with
partially observed margins. The two-market fit solves each owner's pricing
equations jointly. The [debt guide](vignettes/debt-default-merger.Rmd) applies
this to Atlantic City slots and table games. More than two markets or an
estimated outside-share law require complete margins.
Undefined default conditioning raises `financial_zero_survival`, and
quadrature that fails its error bounds raises `financial_integration_failure`.
Historical multi-market diagnostic cases are documented in
[the debt parity addendum](design/debt-parity-diagnostic-addendum-2026-11-01.md).

For isolated source builds, bank economic gates, and release certification,
see [ci/README.md](ci/README.md).
