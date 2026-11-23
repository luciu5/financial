#' Bank merger counterfactual: constructor, posterior mapping, uncertainty deltas
#'
#' Construct a bank fit with [bank_fit()] from supplied numeric point estimates
#' or draws, then use `simulate()` for one merger. No estimation is performed by
#' this workflow. Both post scenarios use the same ownership: competition-only
#' holds baseline liquidity wedges fixed and the full merger permits pooling.
#'
#' `@diagnostics$counterfactual$scenario_diff` reports full merger minus
#' competition-only for changed banks. `uncertainty_delta` instead compares the
#' full merger with each changed bank's own frozen pre-merger reference.
#' Rate inputs/outputs are decimals; multiply a rate difference by 10000 for
#' basis points. Loan and deposit rate increases have different customer meanings.
#'
#' For one supplied draw, each quantity is a list with `value` and `n_draws`.
#' Multiple draws give mean/sd/q05/q50/q95/n_draws and difference-sign summaries.
#' `counts` and `failures` report coverage by stage and source draw. A
#' partial summary uses the draws that completed its stage. Paired offsets
#' require both scenarios. The representative model comes from the first
#' certified full scenario, or is NULL if every full scenario failed.
#'
#' Read `vignette("bank-liquidity-merger", package = "financial")` when available,
#' or follow the source-guide link in the repository README.
#'
#' @name BankFit-lifecycle
#' @include BankEquilibrium.R
NULL

## ---------------------------------------------------------------------
## bank_fit(): the two-argument Stan-posterior-ingestion constructor.
## ---------------------------------------------------------------------

#' @keywords internal
#' @noRd
.bank_align <- function(x, labels, what) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.null(names(x))) {
    missing <- setdiff(labels, names(x))
    if (length(missing) > 0) {
      stop("'", what, "' is missing entries for bank(s): ", paste(missing, collapse = ", "))
    }
    return(x[labels])
  }
  if (length(x) != length(labels)) {
    stop("'", what, "' must either be named (by bank id) or have length ",
      length(labels), " (== number of unique banks), in sort(unique(bank_id)) order.")
  }
  stats::setNames(x, labels)
}

#' Build one `BankMarket` from a single parameter draw + structural data
#'
#' Parity migration of `simulate_merger_exposure.R`'s `STEP 1-3` (load
#' inputs, derive Stan primitives, calibrate baseline) for ONE posterior
#' draw. Called once per draw by [bank_fit()].
#'
#' @param draw A named numeric vector (one Stan posterior draw / point
#'   estimate).
#' @param data The two-argument `bank_fit(data = ...)` structural-data list;
#'   see [bank_fit()] for the full field contract.
#' @return A calibrated `BankMarket` object with `pricePre` set to the
#'   bank-level observed footprint-weighted baseline rates, and
#'   `omega_L`/`omega_D`/`baseLambda_L`/`baseLambda_D`/`baseSigma_W`/
#'   `baseMean_L`/`baseMean_D`/`liquidityPressure` calibrated per bank.
#' @keywords internal
#' @noRd
.bank_market_from_draw <- function(draw, data) {
  bank_id <- as.character(data$bank_id)
  market_id <- as.character(data$market_id)
  labels <- sort(unique(bank_id))
  nBanks <- length(labels)
  n <- length(bank_id)

  ## Renormalize baseline conditional shares to sum to 1 within market
  ## (matches simulate_merger_exposure.R's df_year %>% group_by(market_id) %>%
  ## mutate(s_cond_L = s_cond_L / sum(s_cond_L), ...)).
  s_cond_L0 <- data$s_cond_L / stats::ave(data$s_cond_L, market_id, FUN = sum)
  s_cond_D0 <- data$s_cond_D / stats::ave(data$s_cond_D, market_id, FUN = sum)

  prim <- derive_bank_primitives(draw, list(
    H_out_L = data$H_out_L, H_out_D = data$H_out_D,
    out_iv_L = data$out_iv_L, out_iv_D = data$out_iv_D,
    market_state_region_id = data$market_state_region_id,
    rho_out_L = data$rho_out_L, rho_out_D = data$rho_out_D
  ))

  K_cost_L <- ncol(data$W_L)
  K_cost_D <- ncol(data$W_D)
  eta_L <- if (K_cost_L > 0) bank_param_vector(draw, "eta_L", K_cost_L) else numeric(0)
  eta_D <- if (K_cost_D > 0) bank_param_vector(draw, "eta_D", K_cost_D) else numeric(0)
  cost_raw_L <- if (K_cost_L > 0) as.numeric(data$W_L %*% eta_L) else rep(0, n)
  cost_raw_D <- if (K_cost_D > 0) as.numeric(data$W_D %*% eta_D) else rep(0, n)

  group_id <- as.character(data$group_id %||% bank_id)
  groupLevels <- sort(unique(group_id))
  gamma_psi <- bank_param_vector(draw, "gamma_psi", ncol(data$Z_psi))
  psiByGroup <- calc_bank_psi(data$Z_psi, gamma_psi)
  names(psiByGroup) <- groupLevels
  ## one liquidity-friction group per bank, per this row's group -> first
  ## occurrence (matches simulate_merger_exposure.R's
  ## `Z_psi[df_year$group_id[rows_b[1]], ]` -- the group is constant within
  ## a bank in the legacy panel; we take the first observed group per bank).
  bankGroup <- vapply(labels, function(b) group_id[match(b, bank_id)], character(1))
  psiBank <- psiByGroup[bankGroup]

  equity <- .bank_align(data$equity, labels, "equity")
  liquidAssets <- .bank_align(data$liquid_assets, labels, "liquid_assets")
  ## Total bank assets (Call-Report `assets`) -- used ONLY as the
  ## psiRule = "asset_weighted" weight. Optional: NA per bank if the caller
  ## doesn't supply data$assets, in which case .bank_group_liquidity() falls
  ## back to liquidAssets+equity WITH AN EXPLICIT WARNING (see BankClasses.R's
  ## roxygen note on this slot -- a red-team-flagged silent substitution).
  assetsIn <- if (is.null(data$assets)) {
    stats::setNames(rep(NA_real_, nBanks), labels)
  } else {
    .bank_align(data$assets, labels, "assets")
  }
  ownerPre <- as.character(.bank_align(data$ownerPre %||% stats::setNames(labels, labels), labels, "ownerPre"))
  ownerPost <- as.character(.bank_align(data$ownerPost %||% ownerPre, labels, "ownerPost"))
  reoptimizing <- as.logical(.bank_align(data$reoptimizing %||% stats::setNames(rep(TRUE, nBanks), labels), labels, "reoptimizing"))
  liquidityPressureIn <- data$liquidity_pressure
  if (!is.null(liquidityPressureIn)) liquidityPressureIn <- .bank_align(liquidityPressureIn, labels, "liquidity_pressure")

  ## Antitrust's own validity method warns "'ownerPost' and 'ownerPre' are
  ## the same" whenever they're identical -- expected and benign here, since
  ## bank_fit() builds the CALIBRATED baseline before any merger is
  ## specified (data$ownerPost defaults to data$ownerPre, i.e. "no merger
  ## yet"); simulate(BankFit, ownerPost = ...) sets a real post-merger
  ## ownership afterwards. Suppressed to avoid noise on every bank_fit()
  ## call; a genuinely mismatched ownerPre/ownerPost still validates
  ## normally (no other validity checks are suppressed).
  prelim <- suppressWarnings(new("BankMarket",
    labels = labels, ownerPre = ownerPre, ownerPost = ownerPost,
    marketID = market_id, bankRow = bank_id,
    marketSize_L = data$market_size_L, marketSize_D = data$market_size_D,
    sCondBase_L = s_cond_L0, sCondBase_D = s_cond_D0,
    rBase_L = data$r_L, rBase_D = data$r_D,
    alpha_L = prim$alpha_L, alpha_D = prim$alpha_D,
    outsideMu_L = prim$outside_mu_L, outsideMu_D = prim$outside_mu_D,
    phiOut_L = prim$phi_out_L, phiOut_D = prim$phi_out_D,
    costRaw_L = cost_raw_L, costRaw_D = cost_raw_D,
    riskFreeRate = data$r_f,
    equity = as.numeric(equity), liquidAssets = as.numeric(liquidAssets),
    assets = as.numeric(assetsIn),
    psi = as.numeric(psiBank),
    omega_L = rep(0, nBanks), omega_D = rep(0, nBanks),
    liquidityPressure = rep(0, nBanks),
    baseLambda_L = rep(0, nBanks), baseLambda_D = rep(0, nBanks), baseSigma_W = rep(0, nBanks),
    baseMean_L = rep(0, nBanks), baseMean_D = rep(0, nBanks),
    reoptimizing = reoptimizing,
    loanRateUpper = data$loanRateUpper %||% 0.25,
    depositRateUpper = data$depositRateUpper %||% 0.20,
    psiRule = data$psiRule %||% "asset_weighted",
    control.equ = data$control.equ %||% list(damping = 0.5, tol = 1e-6, max_iter = 250)
  ))

  sharesBase <- .bank_shares_baseline(prelim)
  weights <- .bank_quantity_weights(prelim, sharesBase)
  rowBank <- weights$rowBank
  lev <- factor(rowBank, levels = seq_len(nBanks))

  r_L_bank_pre <- as.numeric(tapply(weights$pi_L * data$r_L, lev, sum))
  r_D_bank_pre <- as.numeric(tapply(weights$pi_D * data$r_D, lev, sum))
  r_L_bank_pre[is.na(r_L_bank_pre)] <- 0
  r_D_bank_pre[is.na(r_D_bank_pre)] <- 0

  ## Pre-merger markups/markdowns at baseline shares (calcMargins(preMerger=TRUE)
  ## does not depend on pricePre being set -- see BankEquilibrium.R).
  marginsPre <- calcMargins(prelim, preMerger = TRUE)
  mcPre0 <- .bank_mc(prelim, marginsPre, TRUE, FALSE) # cost_L/cost_D/r_f_L/r_f_D only; lambda still 0

  ## Raw (uncalibrated) baseline liquidity per bank, using caller-supplied
  ## liquidity_pressure if given, else calc_portfolio_liquidity()'s own
  ## mean_L - mean_D - equity default (mirrors pre_liq_raw in the legacy
  ## script).
  preLiqRaw <- lapply(seq_len(nBanks), function(b) {
    rows <- which(rowBank == b)
    calc_portfolio_liquidity(
      market_size_L = prelim@marketSize_L[rows], market_size_D = prelim@marketSize_D[rows],
      s_cond_L = sharesBase$s_cond_L[rows], s_cond_D = sharesBase$s_cond_D[rows],
      outside_mu_L = sharesBase$outside_mu_L[rows], outside_mu_D = sharesBase$outside_mu_D[rows],
      phi_out_L = prelim@phiOut_L[rows], phi_out_D = prelim@phiOut_D[rows],
      equity = equity[b], liquid_assets = liquidAssets[b],
      liquidity_pressure = if (!is.null(liquidityPressureIn)) liquidityPressureIn[b] else NULL,
      psi = prelim@psi[b], market_id = prelim@marketID[rows]
    )
  })

  liquidityPressureBank <- vapply(preLiqRaw, function(x) x$liquidity_pressure, numeric(1))

  for (b in which(reoptimizing)) {
    target_lambda_L <- r_L_bank_pre[b] - mcPre0$r_f_L[b] - marginsPre$markup_L[b] - mcPre0$cost_L[b]
    target_lambda_D <- mcPre0$r_f_D[b] - marginsPre$markdown_D[b] + mcPre0$cost_D[b] - r_D_bank_pre[b]
    liquidityPressureBank[b] <- calibrate_liquidity_pressure_from_wedges(
      liq = preLiqRaw[[b]], target_lambda_L = target_lambda_L, target_lambda_D = target_lambda_D,
      psi = prelim@psi[b], liquid_assets = liquidAssets[b]
    )
  }

  preLiq <- lapply(seq_len(nBanks), function(b) {
    rows <- which(rowBank == b)
    calc_portfolio_liquidity(
      market_size_L = prelim@marketSize_L[rows], market_size_D = prelim@marketSize_D[rows],
      s_cond_L = sharesBase$s_cond_L[rows], s_cond_D = sharesBase$s_cond_D[rows],
      outside_mu_L = sharesBase$outside_mu_L[rows], outside_mu_D = sharesBase$outside_mu_D[rows],
      phi_out_L = prelim@phiOut_L[rows], phi_out_D = prelim@phiOut_D[rows],
      equity = equity[b], liquid_assets = liquidAssets[b],
      liquidity_pressure = liquidityPressureBank[b],
      psi = prelim@psi[b], market_id = prelim@marketID[rows]
    )
  })

  baseLambda_L <- vapply(preLiq, function(x) x$lambda_liq_L, numeric(1))
  baseLambda_D <- vapply(preLiq, function(x) x$lambda_liq_D, numeric(1))
  baseSigma_W <- vapply(preLiq, function(x) x$sigma_W, numeric(1))
  baseMean_L <- vapply(preLiq, function(x) x$mean_L, numeric(1))
  baseMean_D <- vapply(preLiq, function(x) x$mean_D, numeric(1))

  omega_L <- rep(0, nBanks)
  omega_D <- rep(0, nBanks)
  for (b in which(reoptimizing)) {
    omega_L[b] <- r_L_bank_pre[b] - mcPre0$r_f_L[b] - marginsPre$markup_L[b] - mcPre0$cost_L[b] - baseLambda_L[b]
    omega_D[b] <- r_D_bank_pre[b] - mcPre0$r_f_D[b] + marginsPre$markdown_D[b] - mcPre0$cost_D[b] + baseLambda_D[b]
  }

  if (any(!is.finite(c(r_L_bank_pre, r_D_bank_pre, omega_L, omega_D, baseSigma_W,
                       baseLambda_L, baseLambda_D, baseMean_L, baseMean_D))))
    stop("Calibration produced nonfinite baseline rates or liquidity quantities.")
  attr(prelim, "bank_base_penalty") <- vapply(preLiq, function(x) x$expected_liq_penalty, numeric(1))
  prelim@omega_L <- omega_L
  prelim@omega_D <- omega_D
  prelim@liquidityPressure <- liquidityPressureBank
  prelim@baseLambda_L <- baseLambda_L
  prelim@baseLambda_D <- baseLambda_D
  prelim@baseSigma_W <- baseSigma_W
  prelim@baseMean_L <- baseMean_L
  prelim@baseMean_D <- baseMean_D
  prelim@pricePre <- c(r_L_bank_pre, r_D_bank_pre)
  names(prelim@pricePre) <- c(paste0(labels, ":L"), paste0(labels, ":D"))
  prelim@mcPre <- c(mcPre0$r_f_L + mcPre0$cost_L + baseLambda_L, mcPre0$r_f_D + mcPre0$cost_D - baseLambda_D)

  prelim
}

#' Construct a bank fit from point estimates or posterior draws
#'
#' Two-argument constructor per `design/STAN-BANKFIT-MAPPING.md`:
#' `parameters` supplies the 15-parameter minimal sufficient Stan draw set
#' (`alpha_bar_L`, `alpha_bar_D`, `sigma_alpha_state_L`,
#' `sigma_alpha_state_D`, `alpha_state_raw_L[1..R_state]`,
#' `alpha_state_raw_D[1..R_state]`, `theta_out_L[1..K_out_L]`,
#' `theta_out_D[1..K_out_D]`, `alpha_out_L`, `alpha_out_D`, `log_phi_bar_L`,
#' `log_phi_bar_D`, `eta_L[1..K_cost]`, `eta_D[1..K_cost]`,
#' `gamma_psi[1..K_psi]`) as EITHER a single named numeric vector (point
#' estimate or one draw) or a matrix/data.frame of `N_draws` rows (columns
#' named with either the `name[i]` or `name.i` convention -- both accepted,
#' see `normalize_bank_draws()` (internal)); `data` supplies everything the
#' deterministic solver needs that is NOT in the posterior.
#'
#' @param parameters A named numeric vector (point estimate), or a matrix or
#'   data.frame with one draw per row and named parameter columns. CmdStanR and
#'   `posterior` draw objects are accepted when `posterior` is installed; no
#'   Stan toolchain is required for vector/matrix/data.frame inputs.
#' @param data A list with the following elements (row-level fields have
#'   one entry per bank-market observation; bank-level fields have one
#'   entry per unique bank, either named by bank id or given in
#'   `sort(unique(bank_id))` order):
#'   \describe{
#'     \item{`bank_id`, `market_id`}{Row-level bank/market identifiers.}
#'     \item{`s_cond_L`, `s_cond_D`}{Row-level baseline conditional
#'       loan/deposit shares (renormalized to sum to 1 within market).}
#'     \item{`market_size_L`, `market_size_D`}{Row-level market size.}
#'     \item{`r_L`, `r_D`}{Row-level observed baseline loan/deposit rates.
#'       Baseline bank rates use side-specific expected-quantity footprint
#'       weights across these rows, not an unweighted market average. The solver
#'       sets one loan and one deposit rate per bank, common across its markets.}
#'     \item{`r_f`}{Row-level risk-free rate.}
#'     \item{`W_L`, `W_D`}{Row-level cost-shifter design matrices (`N x
#'       K_cost`; `K_cost` may be 0, i.e. zero columns).}
#'     \item{`H_out_L`, `H_out_D`}{Row-level outside-share design matrices
#'       (`N x K_out_{L,D}`) -- see `derive_bank_primitives()`'s roxygen note
#'       on the row-level (vs. legacy deduplicated `out_id`) granularity.}
#'     \item{`out_iv_L`, `out_iv_D`}{Row-level outside instrumental
#'       variable.}
#'     \item{`market_state_region_id`}{Row-level integer index into
#'       `alpha_state_raw_{L,D}`.}
#'     \item{`rho_out_L`, `rho_out_D`}{Optional scalars, default `1`.}
#'     \item{`group_id`}{Optional row-level liquidity-friction group id
#'       (default: `bank_id`, i.e. one friction group per bank -- see
#'       `BankBalanceSheet.R`'s roxygen note on the Z_psi-without-original-
#'       panel resolution). Must be constant within each bank.}
#'     \item{`Z_psi`}{A `G x K_psi` design matrix, one row per distinct
#'       `group_id`, in `sort(unique(group_id))` order.}
#'     \item{`equity`, `liquid_assets`}{Bank-level.}
#'     \item{`assets`}{Optional bank-level total assets used by the default
#'       asset-weighted pooling rule. If omitted, it uses liquid assets plus equity as a proxy and warns.}
#'     \item{`liquidity_pressure`}{Optional bank-level override for the mean
#'       liquidity-stress state; default `NULL` uses
#'       `calc_portfolio_liquidity()`'s own default.}
#'     \item{`ownerPre`, `ownerPost`}{Optional bank-level ownership vectors;
#'       default `ownerPre` = each bank's own id (no pre-existing common
#'       ownership) and `ownerPost = ownerPre` (no merger) -- callers
#'       typically override `ownerPost` in [simulate()] instead of here.}
#'     \item{`reoptimizing`}{Optional bank-level logical; default all
#'       `TRUE.`}
#'     \item{`loanRateUpper`, `depositRateUpper`, `psiRule`,
#'       `control.equ`}{Optional solver controls.}
#'   }
#' @param draw_ids Optional unique row positions in the supplied draws, in
#'   the desired order. The default uses all rows.
#' @param storage `"cached"` calibrates and retains each baseline for repeated
#'   scenarios. `"compact"` retains the required numeric draws, shared inputs
#'   and one representative baseline. Other rows are calibrated on demand.
#' @return A `BankFit` whose model is the first successful calibration.
#'   Diagnostics retain source draw IDs, calibration status and errors. If all
#'   calibration draws fail, a multi-draw fit has a NULL model. A failed
#'   single draw raises an error.
#' @examples
#' bank_id <- rep(c("A", "B", "C"), each = 2)
#' data <- list(
#'   bank_id = bank_id, market_id = rep(c("m1", "m2"), 3),
#'   s_cond_L = c(.4, .3, .35, .4, .25, .3),
#'   s_cond_D = c(.3, .35, .4, .3, .3, .35),
#'   market_size_L = rep(100, 6), market_size_D = rep(120, 6),
#'   r_L = rep(.05, 6), r_D = rep(.02, 6), r_f = rep(.03, 6),
#'   W_L = matrix(0, 6, 0), W_D = matrix(0, 6, 0),
#'   H_out_L = matrix(1, 6, 1), H_out_D = matrix(1, 6, 1),
#'   out_iv_L = rep(0, 6), out_iv_D = rep(0, 6),
#'   market_state_region_id = rep(1L, 6), group_id = bank_id,
#'   Z_psi = matrix(0, 3, 1), equity = c(A = 10, B = 8, C = 12),
#'   liquid_assets = c(A = 5, B = 4, C = 6), assets = c(A = 150, B = 120, C = 180)
#' )
#' parameters <- c(
#'   alpha_bar_L = log(3), alpha_bar_D = log(3),
#'   sigma_alpha_state_L = 0, sigma_alpha_state_D = 0,
#'   `alpha_state_raw_L[1]` = 0, `alpha_state_raw_D[1]` = 0,
#'   `theta_out_L[1]` = 0, `theta_out_D[1]` = 0,
#'   alpha_out_L = -1.7, alpha_out_D = -1.7,
#'   log_phi_bar_L = log(15), log_phi_bar_D = log(15), gamma_psi = 0
#' )
#' bank <- bank_fit(parameters, data)
#' merger <- simulate(bank, ownerPost = c(A = "AB", B = "AB", C = "C"))
#' merger@diagnostics$counterfactual$rates$full_L
#' merger@diagnostics$counterfactual$scenario_diff
#' @seealso `vignette("bank-liquidity-merger", package = "financial")`
#'   for a point-estimate task and interpretation; the repository README links
#'   source guides when rendered articles are not installed.
#' @export
bank_fit <- function(parameters, data, draw_ids = NULL, storage = c("cached", "compact")) {
  storage <- match.arg(storage)
  input <- normalize_bank_draws(parameters, data, draw_ids)
  n <- nrow(input$values)
  models <- vector("list", n)
  errors <- rep(NA_character_, n)
  first <- NA_integer_
  for (i in seq_len(n)) {
    model <- tryCatch(.bank_market_from_draw(bank_draw_row(input$values, i), data),
                      error = identity)
    if (inherits(model, "error")) {
      errors[i] <- conditionMessage(model)
      if (n == 1L) stop(model)
      next
    }
    models[[i]] <- model
    if (is.na(first)) first <- i
    if (storage == "compact") break
  }
  representative <- if (!is.na(first)) models[[first]]
  calibration <- ifelse(is.na(errors), "calibrated", "failed")
  if (storage == "compact" && !is.na(first)) calibration[seq_len(n) > first] <- "pending"
  status <- if (all(calibration == "failed")) "failed" else if (any(calibration == "pending")) "pending" else if (any(calibration == "failed")) "partial" else "completed"
  if (any(!is.na(errors)))
    warning(sum(!is.na(errors)), " bank calibration draw(s) failed. See diagnostics$calibration_failures.", call. = FALSE)
  new("BankFit",
    spec = list(family = "bank", conduct = "nash-in-rates", liquidity = "beta-shortfall"),
    model = representative,
    parameters = list(n_draws = n, draw_names = colnames(input$values)),
    observed = list(bank_id = data$bank_id, market_id = data$market_id,
      labels = sort(unique(as.character(data$bank_id)))),
    diagnostics = list(status = status, model_class = "BankMarket", n_draws = n,
      draw_info = input$info, storage = storage, calibration_status = calibration, calibration_failures = errors,
      representative_draw = if (!is.na(first)) input$info$row[first] else NA_integer_,
      draws = if (storage == "cached") models,
      compact = if (storage == "compact")
        list(values = input$values, data = data, first = first, baseline = representative))
  )
}

.bank_baseline <- function(fit, i) {
  diag <- fit@diagnostics
  if (!is.null(diag$calibration_failures) && !is.na(diag$calibration_failures[i]))
    stop(diag$calibration_failures[[i]], call. = FALSE)
  if (is.null(diag$compact)) return(diag$draws[[i]])
  compact <- diag$compact
  if (identical(i, compact$first)) return(compact$baseline)
  .bank_market_from_draw(bank_draw_row(compact$values, i), compact$data)
}

## ---------------------------------------------------------------------
## simulate(): the merger counterfactual, mapped over posterior draws.
## ---------------------------------------------------------------------

#' Solve one draw's merger counterfactual (both decomposition scenarios)
#'
#' Parity migration of `simulate_merger_exposure.R`'s `STEP 5`: solves the
#' `"Competition-only"` (`dynamicLiquidity = FALSE`) and `"Full Merger"`
#' (`dynamicLiquidity = TRUE`) post-merger scenarios under the SAME
#' `ownerPost`, and reports the uncertainty-delta outputs required by
#' `design/ARCHITECTURE.md`'s "Counterfactual uncertainty response" (default
#' exposure-only path): `Delta Var(pooled shortfall W-tilde)` (`sigma_W^2`
#' pre vs. post), `Delta shadow-cost Lambda`, and `Delta E[Gamma]` (the
#' diversification effect of pooling -- proxied here by the change in the
#' expected liquidity penalty `E[Gamma] = expected_liq_penalty`, i.e. the
#' quadratic liquidity cost itself, since `stability` does not separately
#' name a `Gamma` object -- `Lambda` IS `Gamma`'s marginal price and
#' `expected_liq_penalty` IS `E[Gamma]`; see `BankRisk.R`'s
#' `calc_portfolio_liquidity()` docs).
#'
#' @keywords internal
#' @noRd
.bank_simulate_one_draw <- function(model, ownerPost) {
  if (!is.null(ownerPost)) model@ownerPost <- ownerPost
  n <- length(model@labels)
  L <- seq_len(n)
  D <- n + L
  changed <- which(model@ownerPost %in% model@ownerPost[model@ownerPre != model@ownerPost])
  layout <- .bank_layout(model)
  comp <- tryCatch(.bank_equilibrium(model, FALSE, layout = layout), error = identity)
  comp_ok <- !inherits(comp, "error")
  if (!length(changed)) {
    full <- comp
  } else {
    full <- tryCatch(.bank_equilibrium(model, TRUE,
      start = if (comp_ok) comp$rates else model@pricePre, layout = layout), error = identity)
    if (comp_ok && inherits(full, "error")) {
      retry <- model
      retry@control.equ$damping <- min(.1, model@control.equ$damping %||% .5)
      full <- tryCatch(.bank_equilibrium(retry, TRUE, layout = layout), error = identity)
      if (!inherits(full, "error")) full$diagnostic$start <- "observed_damped_retry"
    }
  }
  values <- list(pre_L = model@pricePre[L], pre_D = model@pricePre[D])
  collect <- function(sol) list(L = unname(sol$rates[L]), D = unname(sol$rates[D]),
    lambda = (sol$mc$lambda_L + sol$mc$lambda_D) / 2, sigma = sol$mc$sigma_W)
  if (comp_ok) {
    values$comp <- collect(comp)
    if (any(!is.finite(unlist(values$comp)))) comp <- simpleError("Nonfinite competition-only quantities.")
  }
  if (!inherits(full, "error")) {
    values$full <- collect(full)
    delta <- tryCatch({
      penalty <- attr(model, "bank_base_penalty", exact = TRUE)
      if (is.null(penalty)) {
        # Saved BankFit objects predate the cached calibrated baseline penalties.
        penalty <- numeric(n)
        for (b in changed) {
          i <- which(layout$bank == b)
          penalty[b] <- calc_portfolio_liquidity(model@marketSize_L[i], model@marketSize_D[i],
            model@sCondBase_L[i], model@sCondBase_D[i], model@outsideMu_L[i], model@outsideMu_D[i],
            model@phiOut_L[i], model@phiOut_D[i], model@equity[b], model@liquidAssets[b],
            model@liquidityPressure[b], model@psi[b], model@marketID[i])$expected_liq_penalty
        }
      }
      delta_values <- list(delta_var_W = full$mc$sigma_W^2 - model@baseSigma_W^2,
        delta_lambda = values$full$lambda - (model@baseLambda_L + model@baseLambda_D) / 2,
        delta_E_gamma = full$mc$penalty - penalty)
      if (any(!is.finite(unlist(values$full))) ||
          any(!is.finite(unlist(lapply(delta_values, `[`, changed)))))
        stop("Nonfinite full-merger quantities.")
      delta_values
    }, error = identity)
    if (inherits(delta, "error")) full <- delta else values$delta <- delta
  }
  info <- function(sol) {
    if (!inherits(sol, "error")) return(c(list(ok = TRUE), sol$diagnostic))
    list(ok = FALSE, message = conditionMessage(sol), residual = sol$residual,
         method = sol$method, iterations = sol$iterations, evaluations = sol$evaluations)
  }
  list(changed = changed, values = values, calibration = list(ok = TRUE),
       competition = info(comp), full = info(full))
}

#' Aggregate a per-quantity vector of draws into the posterior summary recipe
#'
#' Per `design/STAN-BANKFIT-MAPPING.md`'s "Aggregation recipe"
#' (`gather_merger_results.R:119-188`): `mean`, `sd`, `q05`, `q50`, `q95`,
#' tagged with `n_draws`; if `scenario_diff = TRUE` (this quantity IS a
#' scenario-difference quantity, e.g. Full-Merger minus Competition-only),
#' additionally `posterior_prob_positive = mean(x > 0)` and
#' `posterior_odds_positive`.
#'
#' @keywords internal
#' @noRd
.bank_aggregate_draws <- function(x, scenario_diff = FALSE, requested = length(x)) {
  if (any(!is.finite(x))) stop("Unexpected nonfinite value in a certified bank summary.")
  n <- length(x)
  if (requested == 1L || !n)
    return(list(value = if (n) unname(x[[1L]]) else NA_real_, n_draws = n))
  q <- stats::quantile(x, c(.05, .50, .95), names = FALSE)
  out <- list(mean = mean(x), sd = stats::sd(x), q05 = q[1], q50 = q[2], q95 = q[3], n_draws = n)
  if (scenario_diff) {
    p <- mean(x > 0)
    out$posterior_prob_positive <- p
    out$posterior_odds_positive <- p / (1 - p)
  }
  out
}

#' `simulate()`/`simulate_steps()`/`respecify()` for `BankFit`
#'
#' `simulate()` changes ownership/exposure while holding calibrated Beta
#' participation primitives fixed. Sequential `simulate_steps()`, `respecify()`
#' and opt-in primitive-shift uncertainty steps are not implemented and are not
#' part of this single-step workflow. Numerical failures must be resolved before
#' treating rates as equilibrium predictions; finite rates alone are insufficient.
#'
#' @param object A `BankFit`.
#' @param ownerPost A post-merger bank-level ownership vector (named by bank
#'   id, or in `sort(unique(bank_id))` order) or `NULL` to reuse the
#'   currently fitted post-merger ownership.
#' @param mc.cores Positive integer worker count. Defaults to serial execution.
#'   Workers fork on supported platforms. Windows uses one worker.
#' @param ... Currently unused.
#' @return An updated `BankFit`. `@diagnostics$counterfactual` holds the
#'   per-bank rate/liquidity and difference summaries;
#'   `representative_draw` identifies the source row of the first certified full
#'   solution. The per-stage solver records include residuals and binding rates.
#' @rdname BankFit-lifecycle
#' @export
setMethod("simulate", "BankFit", function(object, ownerPost = NULL, mc.cores = 1L, ...) {
  n <- object@diagnostics$n_draws
  labels <- object@observed$labels
  if (!is.null(ownerPost)) {
    ownerPost <- as.character(.bank_align(ownerPost, labels, "ownerPost"))
    if (anyNA(ownerPost) || any(!nzchar(ownerPost))) stop("Invalid post-merger bank owner.")
  }
  if (length(mc.cores) != 1L || !is.numeric(mc.cores) || !is.finite(mc.cores) ||
      mc.cores < 1 || mc.cores != floor(mc.cores)) stop("mc.cores must be a positive integer.")
  workers <- if (.Platform$OS.type == "windows") 1L else min(n, mc.cores)
  failed <- function(e) list(calibration = list(ok = FALSE, message = conditionMessage(e)))
  run <- function(i) {
    model <- tryCatch(.bank_baseline(object, i), error = identity)
    if (inherits(model, "error")) return(failed(model))
    tryCatch(.bank_simulate_one_draw(model, ownerPost), error = function(e)
      list(calibration = list(ok = TRUE), simulation = list(ok = FALSE, message = conditionMessage(e))))
  }
  results <- if (workers == 1L) lapply(seq_len(n), run) else
    parallel::mclapply(seq_len(n), run, mc.cores = workers, mc.set.seed = FALSE)
  for (i in seq_along(results)) {
    if (inherits(results[[i]], "try-error") || is.null(results[[i]]))
      results[[i]] <- list(worker = list(ok = FALSE, message = "Worker did not return this draw."))
  }
  info <- object@diagnostics$draw_info %||% data.frame(row = seq_len(n))
  valid <- function(stage) vapply(results, function(x) isTRUE(x[[stage]]$ok), logical(1))
  calibrated <- valid("calibration")
  comp <- valid("competition")
  full <- valid("full")
  paired <- comp & full
  stages <- c("worker", "calibration", "simulation", "competition", "full")
  failures <- list()
  for (i in seq_along(results)) for (stage in stages) {
    item <- results[[i]][[stage]]
    if (!is.null(item) && !item$ok)
      failures[[length(failures) + 1L]] <- data.frame(info[i,,drop = FALSE], stage = stage,
        message = item$message, residual = item$residual %||% NA_real_, row.names = NULL)
  }
  if (length(failures)) {
    failures <- do.call(rbind, failures)
    if (n == 1L) stop("Bank draw ", info$row, " failed at ", failures$stage[1], ": ",
                       failures$message[1], call. = FALSE)
    warning(sum(!paired), " of ", n, " bank draw(s) incomplete. Summaries are conditional on success.",
            call. = FALSE)
  } else failures <- data.frame()
  aligned <- which(vapply(results, function(x) !is.null(x$values), logical(1)))
  changed <- if (length(aligned)) results[[aligned[1]]]$changed else integer()
  has_baseline <- calibrated & seq_len(n) %in% aligned
  summarize <- function(fn, include, banks = seq_along(labels), diff = FALSE) {
    values <- lapply(results[include], function(x) fn(x$values))
    stats::setNames(lapply(banks, function(b)
      .bank_aggregate_draws(vapply(values, function(v) v[[b]], numeric(1)), diff, n)), labels[banks])
  }
  cf <- list(n_draws = n, counts = c(requested = n, calibrated = sum(calibrated),
    competition = sum(comp), full = sum(full), paired = sum(paired), incomplete = sum(!paired)),
    conditional_on_success = any(!paired), failures = failures, draw_info = info,
    solver = lapply(results, function(x) x[intersect(stages, names(x))]))
  cf$rates <- list(pre_L = summarize(function(v) v$pre_L, has_baseline),
                   pre_D = summarize(function(v) v$pre_D, has_baseline))
  cf$liquidity <- list()
  for (stage in c("comp", "full")) {
    ok <- if (stage == "comp") comp else full
    for (side in c("L","D"))
      cf$rates[[paste(stage, side, sep = "_")]] <- summarize(function(v) v[[stage]][[side]], ok)
    cf$liquidity[[paste0("lambda_", stage)]] <- summarize(function(v) v[[stage]]$lambda, ok)
    cf$liquidity[[paste0("sigma_W_", stage)]] <- summarize(function(v) v[[stage]]$sigma, ok)
  }
  for (field in c("delta_var_W", "delta_lambda", "delta_E_gamma"))
    cf$uncertainty_delta[[field]] <- summarize(function(v) v$delta[[field]], full, changed, TRUE)
  for (field in c("lambda","L","D")) {
    label <- if (field == "lambda") field else paste0("rate_",field)
    cf$scenario_diff[[paste0(label,"_pooling_offset")]] <- summarize(
      function(v) v$full[[field]] - v$comp[[field]], paired, changed, TRUE)
  }
  object@diagnostics$representative_draw <- NA_integer_
  object@model <- NULL
  if (any(full)) {
    i <- which(full)[1L]
    model <- .bank_baseline(object, i)
    if (!is.null(ownerPost)) model@ownerPost <- ownerPost
    model@pricePost <- stats::setNames(c(results[[i]]$values$full$L, results[[i]]$values$full$D),
                                      rep(labels, 2L))
    object@model <- model
    object@diagnostics$representative_draw <- info$row[i]
  }
  object@diagnostics$status <- if (all(paired)) "completed" else if (any(comp | full)) "partial" else "failed"
  object@diagnostics$calibration_status <- vapply(results, function(x)
    if (is.null(x$calibration)) "pending" else if (x$calibration$ok) "calibrated" else "failed", character(1))
  object@diagnostics$calibration_failures <- vapply(results, function(x)
    x$calibration$message %||% NA_character_, character(1))
  object@diagnostics$route <- "simulate"
  object@diagnostics$counterfactual <- cf
  object
})
