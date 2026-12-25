# financial 0.2.0.9009

- Use `pre` to select the state before a counterfactual (`TRUE`) or its
  outcome (`FALSE`). The argument name has changed. Defaults are unchanged.

# financial 0.2.0.9008

- `simulate()` on a `DebtFit` matches named `ownerPost` and `debtPost`
  vectors by unique product ID. Earlier versions ignored names. Unnamed
  vectors still use fitted row order. For repeated product IDs, pass an
  `updates` data frame keyed by `productID` and `marketID`. Incomplete,
  duplicate or unknown keys now raise errors.

# financial 0.2.0.9007

- Partial-margin debt fits respect changes of currency units. Sorting debt-model inputs now keeps product labels and solver starting prices aligned.

# financial 0.2.0.9006

- Calibrate two-market debt models with partial margins and a fixed outside-share law. The debt guide compares Atlantic City merger forecasts with Table 5.

# financial 0.2.0.9005

- Document the decision and official record for Eldorado/Caesars.

# financial 0.2.0.9004

- Add Atlantic City property inputs and published debt simulations in casinos.

# financial 0.2.0.9002

- Report the instrument in bank rate tables. `compare()` now separates loan
  and deposit rates even if the product labels change. Saved fits with the
  original four labels remain supported.

# financial 0.2.0.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# financial 0.2.0

- Add model discovery and shared construction through antitrust 1.0.1.
- Expose prices, default probabilities, bank tables and draw failures through financial_results().
- Check debt price conditions and stored bank rate residuals with checkEquilibrium().
- Reject incomplete ownership and payment vectors in merger simulations.

- Bank mergers now use the paper’s asset-scaled treasury objective, measured liquidity pressure and fixed-state participation response. Both scenarios reprice treasury risk. Fits consume gamma_kappa and return annual dollar savings.

# financial 0.1.0

- Document complete finite debt margins and runnable debt/bank examples, including optional total assets.
- Use the equilibrium solver's total-asset pooling weights when reporting the bank liquidity-penalty change; retain the existing rates and economic equations.

- Provide separate debt/limited-liability and bank liquidity merger families on the antitrust structural-fit interface.
- Add independent public bank FOC checks for overlapping ownership footprints and pooled liquidity.
- Retain documented legacy numerical limitations; release validation distinguishes converged economics from nonconverged historical solver outputs.

* Repair debt integration support, focal-market handling and extreme Beta
  normalization; correct the calibration Beta mean and proportional-margin
  cost initialization. Reject zero-survival conditioning and unverified roots
  with structured errors; replace invalid legacy parity targets with independent
  economic and integration checks.
