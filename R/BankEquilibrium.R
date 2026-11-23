#' Nash-in-rates equilibrium methods for the `BankMarket` class
#'
#' `calcShares`, `calcMC`, `calcMargins`, `calcPrices` methods for
#' `BankMarket`, migrated (parity migration of the economics, generalized
#' representation -- see below) from the exposure-based footprint-wide
#' merger solver in `stability/code/simulate_merger_exposure.R` (SHA
#' `cc95e2e0`): the damped fixed-point solver with an `nleqslv` Broyden
#' fallback (`solve_equilibrium_exposure()`/`pricing_map_exposure()`), the
#' bank-level Nash-in-rates first-order conditions
#' (`build_deriv_matrices()`), and liquidity pooling on merger
#' (`pricing_map_exposure()`'s `dynamic_liquidity` branch calling
#' `calc_portfolio_liquidity()` from `BankRisk.R`).
#'
#' @section Key structural fact preserved from the legacy script:
#' `simulate_merger_exposure.R` never "solves" a pre-merger equilibrium --
#' pre-merger rates, shares, markups, cost shifters, and liquidity shadow
#' costs are all directly OBSERVED/measured from the panel (`STEP 3:
#' Calibrate Base Utility & Pre-Merger Baseline`), and used only to back out
#' the pricing residual `omega` and the liquidity-pressure target
#' (`calibrate_liquidity_pressure_from_wedges()`, `BankBalanceSheet.R`). The
#' fixed-point/Broyden solver (`solve_equilibrium_exposure()`) is invoked
#' ONLY for post-merger counterfactual scenarios, always under
#' `ownerPost_mat` (both the "Competition-only" `dynamic_liquidity = FALSE`
#' and "Full Merger" `dynamic_liquidity = TRUE` scenarios use
#' `ownerPost_mat`; they differ only in whether liquidity is pooled). This
#' migration preserves that structure exactly: `calcShares`/`calcMargins`/
#' `calcMC(preMerger = TRUE)` read straight from `object`'s baseline slots
#' (`sCondBase_L`/`_D`, `outsideMu_L`/`_D`, `baseLambda_L`/`_D`, ...) with NO
#' price-implied recomputation; `calcPrices(preMerger = TRUE)` simply
#' returns `object@pricePre` (already-observed data, not solved). Only the
#' `preMerger = FALSE` methods run the price-implied share/margin/liquidity
#' recomputation and the fixed-point/Broyden equilibrium search.
#'
#' Candidates are checked against bank-level marginal profits on both sides.
#' At a binding rate limit the marginal profit must point out of the feasible
#' interval. Failed fixed-point candidates trigger bounded root-finding retries.
#' A numerical failure raises an error when no candidate passes.
#'
#' @section Generalization from the legacy 2-bank exposure script:
#' `simulate_merger_exposure.R` is written for exactly ONE pairwise merger
#' (`bank_a_id`/`bank_b_id`) and special-cases their 2x2 FOC block. The
#' economics generalize losslessly to an arbitrary ownership structure: the
#' FOC system `ownerMat * t(deriv)` IS genuinely block-diagonal by ownership
#' GROUP (common ownership is an equivalence relation), so this migration
#' solves each ownership-group block directly (`.bank_solve_markup_block()`,
#' partitioned by owner label -- NOT by the FOC matrix's incidental zero
#' pattern, which undercounts chain-connected 3+-bank groups; see the
#' correctness note on that function) instead of hard-coding a 2x2 case. This
#' supports mergers among more than two banks and multiple simultaneous
#' merging pairs, a strict generalization that reduces to the legacy 2-bank
#' behavior exactly when there is exactly one 2-bank merging pair.
#'
#' @section Generalization: no exposure-threshold bank/market selection:
#' `simulate_merger_exposure.R`'s `STEP 2` iteratively searches for an
#' exposure threshold that keeps the "reoptimizing" competitor-bank/market
#' set below a size cap, for tractability on a specific large real-world
#' panel. That search is data-selection PLUMBING, not part of the priced
#' economics (`design/ARCHITECTURE.md` scopes this migration to "solver +
#' primitives only"). `BankMarket@reoptimizing` is instead supplied directly
#' by the caller (default: all banks reoptimize) -- the FOC/fixed-point/
#' liquidity-pooling economics that operate on that set are migrated
#' unchanged.
#'
#' @section Generalization: no Stan G-group reference-row panel:
#' The legacy script inverts each row's mean utility relative to a
#' `ref_bank_id`/`ref_row_id` supplied by the original Stan panel (see
#' `design/STAN-BANKFIT-MAPPING.md`'s Z_psi UNKNOWN). A fresh `BankFit`
#' caller has no such panel. This migration uses the SAME closed-form
#' logit-inversion trick `LogitDebt`/`logit.debt()` already use for their
#' `normIndex` product (`DebtEquilibrium.R`'s `calcSlopes`): within each
#' market, the FIRST row (in the row order supplied to the constructor) is
#' the reference row, and the counterfactual mean-utility offset is
#' recovered relative to it (`.bank_base_utility()`). This is the same
#' mathematical operation at variable-market-size granularity, not a new
#' economic assumption.
#'
#' @name BankMarket-methods
#' @param object A `BankMarket`.
#' @param preMerger When `TRUE`, return the OBSERVED baseline (data, not
#'   solved). When `FALSE`, return the counterfactual/post-merger regime
#'   (`ownerPost`); requires `object@pricePost` to have been solved (via
#'   [calcPrices()]) for `calcShares()`/`calcMargins()`/`calcMC()`.
#' @param dynamicLiquidity When `TRUE` (only meaningful for `preMerger =
#'   FALSE`), banks whose ownership CHANGED between `ownerPre` and
#'   `ownerPost` have their liquidity distributions POOLED (per
#'   `design/ARCHITECTURE.md`: "Merger changes ownership internalization and
#'   pools the combined entity's liquidity distribution") before pricing
#'   `Lambda`. When `FALSE`, every bank keeps its own frozen baseline
#'   liquidity shadow cost even post-merger -- this is the
#'   "Competition-only" counterfactual scenario in
#'   `simulate_merger_exposure.R` (ownership/pricing changes but liquidity
#'   risk is NOT pooled), used as a decomposition device in
#'   `BankCounterfactual.R`.
#' @param ... Additional arguments (currently unused; retained for generic
#'   compatibility).
#' @include BankBalanceSheet.R
NULL

## ---------------------------------------------------------------------
## Internal row/market bookkeeping.
## ---------------------------------------------------------------------

#' @keywords internal
#' @noRd
.bank_ref_row <- function(object) {
  ave(seq_along(object@marketID), object@marketID, FUN = function(i) i[1])
}

#' @keywords internal
#' @noRd
.bank_base_utility <- function(object) {
  ref <- .bank_ref_row(object)
  list(
    L = log(object@sCondBase_L) - log(object@sCondBase_L[ref]) -
      object@alpha_L * (object@rBase_L - object@rBase_L[ref]),
    D = log(object@sCondBase_D) - log(object@sCondBase_D[ref]) -
      object@alpha_D * (object@rBase_D - object@rBase_D[ref]),
    ref = ref
  )
}

#' Row-level conditional & outside shares at a given bank-level rate vector
#'
#' Generalization of `simulate_merger_exposure.R`'s `pricing_map_exposure()`
#' steps 2-3 (`u_diff_L`/`s_cond_L_next`/`update_outside_moments()`) to an
#' arbitrary market layout (see the `BankMarket-methods` roxygen notes on
#' the reference-row generalization). Used ONLY for the `preMerger = FALSE`
#' (price-implied) regime; the `preMerger = TRUE` baseline reads
#' `object@sCondBase_L`/`_D` directly (see [calcShares()]).
#'
#' @keywords internal
#' @noRd
.bank_layout <- function(object, preMerger = FALSE) {
  bank <- match(object@bankRow, object@labels)
  market <- match(object@marketID, unique(object@marketID))
  active <- which(object@reoptimizing)
  owners <- if (preMerger) object@ownerPre else object@ownerPost
  blocks <- unname(split(active, owners[active]))
  rows <- lapply(blocks, function(b) {
    i <- which(bank %in% b)
    unname(split(i, market[i]))
  })
  pairs <- Map(function(b, markets) {
    i <- unlist(lapply(markets, function(m) rep(m, each = length(m))), use.names = FALSE)
    j <- unlist(lapply(markets, function(m) rep(m, times = length(m))), use.names = FALSE)
    cell <- match(bank[j], b) + length(b) * (match(bank[i], b) - 1L)
    list(i = i, j = j, cell = cell, cells = sort(unique(cell)), n = length(b))
  }, blocks, rows)
  list(pairs = pairs, bank = bank, market = market, marketRows = unname(split(seq_along(bank), market)),
       base = .bank_base_utility(object), blocks = blocks, rows = rows, active = active)
}

.bank_sum <- function(x, group) {
  as.numeric(rowsum(x, group, reorder = TRUE))
}

.bank_calc_shares_row <- function(object, r_L_bank, r_D_bank, layout = .bank_layout(object)) {
  market <- layout$market
  base <- layout$base
  side <- function(rate, alpha, utility, s0, r0, outside) {
    r <- rate[layout$bank]
    u <- utility + alpha * (r - r[base$ref])
    market_max <- function(x) vapply(layout$marketRows, function(i) max(x[i]), numeric(1))
    z <- exp(u - market_max(u)[market])
    share <- z / .bank_sum(z, market)[market]
    log_weight <- log(s0) + alpha * (r - r0)
    mx <- market_max(log_weight)
    log_iv <- mx + log(.bank_sum(exp(log_weight - mx[market]), market))
    log_iv <- pmax(pmin(log_iv, 20), -20)
    mu <- stats::plogis(stats::qlogis(outside) - log_iv[market])
    list(share = share, mu = pmin(pmax(mu, 1e-9), 1 - 1e-9))
  }
  loan <- side(r_L_bank, object@alpha_L, base$L, object@sCondBase_L, object@rBase_L, object@outsideMu_L)
  deposit <- side(r_D_bank, object@alpha_D, base$D, object@sCondBase_D, object@rBase_D, object@outsideMu_D)
  s_cond_L <- loan$share
  s_cond_D <- deposit$share
  mu_L <- loan$mu
  mu_D <- deposit$mu
  list(
    s_cond_L = s_cond_L, s_cond_D = s_cond_D,
    outside_mu_L = mu_L, outside_mu_D = mu_D,
    q1_L = beta_inside_mean(mu_L), q1_D = beta_inside_mean(mu_D),
    q2_L = beta_inside_second(mu_L, object@phiOut_L),
    q2_D = beta_inside_second(mu_D, object@phiOut_D)
  )
}

#' @keywords internal
#' @noRd
.bank_shares_baseline <- function(object) {
  list(
    s_cond_L = object@sCondBase_L, s_cond_D = object@sCondBase_D,
    outside_mu_L = object@outsideMu_L, outside_mu_D = object@outsideMu_D,
    q1_L = beta_inside_mean(object@outsideMu_L), q1_D = beta_inside_mean(object@outsideMu_D),
    q2_L = beta_inside_second(object@outsideMu_L, object@phiOut_L),
    q2_D = beta_inside_second(object@outsideMu_D, object@phiOut_D)
  )
}

## ---------------------------------------------------------------------
## calcShares(): public entry point.
## ---------------------------------------------------------------------

#' @rdname BankMarket-methods
#' @export
setMethod(
  f = "calcShares",
  signature = "BankMarket",
  definition = function(object, preMerger = TRUE, ...) {
    if (preMerger) {
      return(.bank_shares_baseline(object))
    }
    nBanks <- length(object@labels)
    if (length(object@pricePost) != 2 * nBanks) {
      stop("calcShares(BankMarket, preMerger=FALSE) requires 'pricePost' to be ",
        "set (length 2 * nBanks); run calcPrices(preMerger=FALSE) first.")
    }
    r_L_bank <- object@pricePost[seq_len(nBanks)]
    r_D_bank <- object@pricePost[nBanks + seq_len(nBanks)]
    .bank_calc_shares_row(object, r_L_bank, r_D_bank)
  }
)

## ---------------------------------------------------------------------
## Bank-level expected-quantity weights (calc_footprint_weights equivalent).
## ---------------------------------------------------------------------

#' @keywords internal
#' @noRd
.bank_quantity_weights <- function(object, shares, rowBank = match(object@bankRow, object@labels)) {
  q_L <- object@marketSize_L * shares$s_cond_L * shares$q1_L
  q_D <- object@marketSize_D * shares$s_cond_D * shares$q1_D
  Q_L <- .bank_sum(q_L, rowBank)
  Q_D <- .bank_sum(q_D, rowBank)

  pi_L <- q_L / ifelse(Q_L[rowBank] > 0, Q_L[rowBank], 1)
  pi_D <- q_D / ifelse(Q_D[rowBank] > 0, Q_D[rowBank], 1)

  list(Q_L = Q_L, Q_D = Q_D, pi_L = pi_L, pi_D = pi_D, rowBank = rowBank)
}

## ---------------------------------------------------------------------
## calcMargins(): bank-level Nash-in-rates FOC markups/markdowns.
## Generalizes build_deriv_matrices() + the 2x2/scalar solves in
## pricing_map_exposure() (see the block-solve generalization note above).
## ---------------------------------------------------------------------

#' @keywords internal
#' @noRd
.bank_owner_derivative <- function(coef, share, q1, q2, pairs) {
  # Column-major indices below already represent the TRANSPOSED derivative.
  v <- -coef[pairs$i] * share[pairs$i] * q2[pairs$i] * share[pairs$j]
  own <- pairs$i == pairs$j
  v[own] <- v[own] + coef[pairs$i[own]] * share[pairs$i[own]] * q1[pairs$i[own]]
  flat <- numeric(pairs$n^2)
  flat[pairs$cells] <- .bank_sum(v, pairs$cell)
  matrix(flat, pairs$n, pairs$n)
}

#' Solve a (possibly block-diagonal) Nash-in-rates FOC system for markups
#'
#' Generalizes the legacy script's per-bank scalar division (unmerged banks)
#' and 2x2 `solve()` (the two merging banks) to an arbitrary ownership-group
#' block structure -- see the `BankMarket-methods` roxygen note on this
#' generalization. `sign = -1` reproduces the legacy loan-side convention
#' (`markup_L <- -Q_L/deriv_L`); `sign = 1` reproduces the legacy deposit-side
#' convention (`markdown_D <- Q_D/deriv_D`).
#'
#' @section Blocks are OWNERSHIP groups, not the FOC matrix's zero pattern:
#' A red-team review (2026-09) found that partitioning by the FOC matrix's
#' incidental zero pattern (one-hop neighbors in `foc[i,] != 0`) is WRONG for
#' chain-connected ownership groups of 3+ banks: if bank A and bank C are
#' commonly owned with B but A and C have no direct cross-derivative (e.g. no
#' shared market), a one-hop scan splits {A,B,C} into overlapping 2-bank
#' blocks {A,B} and {B,C} that are solved and OVERWRITTEN independently,
#' violating A's and B's own FOC by a material margin (verified: residual up
#' to ~0.15 on a synthetic 3-bank chain, vs machine-epsilon for the true joint
#' solve; see `tests/testthat/test-bank-blocksolve.R`). Common ownership is an
#' EQUIVALENCE RELATION (reflexive/symmetric/transitive on "same owner"), so
#' partitioning by `blockId` (one id per distinct owner among the reoptimizing
#' banks) is the economically correct block structure -- it is exact by
#' construction, not an approximation, and the FOC system restricted to that
#' partition is genuinely block-diagonal regardless of which cross-derivatives
#' happen to be nonzero within a group.
#'
#' @param foc A K x K ownership-weighted derivative matrix.
#' @param Q A length-K quantity-weight vector.
#' @param sign +/-1, see above.
#' @param blockId A length-K vector (any type with meaningful `==`) giving the
#'   ownership-group id of each of the K rows/columns; rows with the same
#'   `blockId` are solved as one joint block. Required -- do not infer blocks
#'   from `foc`'s zero pattern.
#' @keywords internal
#' @noRd
.bank_solve_markup_block <- function(foc, Q, sign, blockId) {
  K <- nrow(foc)
  out <- numeric(K)
  for (id in unique(blockId)) {
    block <- which(blockId == id)
    if (length(block) == 1L) {
      if (!is.finite(foc[block, block]) || foc[block, block] == 0)
        stop("Singular ownership block in the bank margin equations.")
      out[block] <- sign * Q[block] / foc[block, block]
      next
    }
    sol <- try(as.numeric(solve(foc[block, block, drop = FALSE], Q[block])), silent = TRUE)
    if (inherits(sol, "try-error") || any(!is.finite(sol)))
      stop("Singular ownership block in the bank margin equations.")
    out[block] <- sign * sol
  }
  out
}

.bank_margins <- function(object, shares, layout) {
  weights <- .bank_quantity_weights(object, shares, layout$bank)
  solve_side <- function(coef, share, q1, q2, Q, sign) {
    matrices <- lapply(layout$pairs, function(p) .bank_owner_derivative(coef, share, q1, q2, p))
    margin <- numeric(length(object@labels))
    for (k in seq_along(matrices)) {
      b <- layout$blocks[[k]]
      margin[b] <- .bank_solve_markup_block(matrices[[k]], Q[b], sign, rep.int(1L, length(b)))
    }
    list(margin = margin, matrices = matrices)
  }
  L <- solve_side(object@alpha_L * object@marketSize_L, shares$s_cond_L,
    shares$q1_L, shares$q2_L, weights$Q_L, -1)
  D <- solve_side(object@alpha_D * object@marketSize_D, shares$s_cond_D,
    shares$q1_D, shares$q2_D, weights$Q_D, 1)
  list(markup_L = L$margin, markdown_D = D$margin, Q_L = weights$Q_L, Q_D = weights$Q_D,
       shares = shares, weights = weights, F_L = L$matrices, F_D = D$matrices)
}

#' @rdname BankMarket-methods
#' @export
setMethod(
  f = "calcMargins",
  signature = "BankMarket",
  definition = function(object, preMerger = TRUE, ...) {
    layout <- .bank_layout(object, preMerger)
    margins <- .bank_margins(object, calcShares(object, preMerger), layout)
    margins[c("markup_L", "markdown_D", "Q_L", "Q_D", "shares", "weights")]
  }
)

#' @rdname BankMarket-methods
#' @export
setMethod(
  f = "calcSlopes",
  signature = "BankMarket",
  definition = function(object, ...) {
    ## The bank module ingests already-calibrated Stan-posterior primitives
    ## (via bank_fit(parameters=)); it does not run an antitrust-style
    ## calcSlopes demand-calibration. Fail explicitly (per ARCHITECTURE's
    ## "unsupported operations should fail explicitly") rather than relying on
    ## R's cryptic "unable to find an inherited method" dispatch error.
    stop(
      "calcSlopes() is not supported for BankMarket: the bank module consumes ",
      "pre-calibrated Stan-posterior parameters supplied to bank_fit(parameters=), ",
      "rather than calibrating demand slopes from margins. See ?bank_fit."
    )
  }
)

## ---------------------------------------------------------------------
## calcMC(): bank-level "everything but markup" implied-rate components,
## with liquidity pooling on merger (design/ARCHITECTURE.md's "Merger ...
## pools the combined entity's liquidity distribution").
## ---------------------------------------------------------------------

#' Pooled (or frozen) bank-level liquidity shadow cost
#'
#' Mirrors `simulate_merger_exposure.R`'s `pricing_map_exposure()` STEP 6
#' exactly: `lambda_L_curr`/`lambda_D_curr`/`sigma_W_curr` START as each
#' bank's own FROZEN baseline (`object@baseLambda_L`/`_D`/`baseSigma_W`,
#' the migrated `pre_liq` object -- computed once at `bank_fit()` time from
#' each bank's own pre-merger rows), and are OVERRIDDEN only for banks whose
#' post-merger owner differs from their pre-merger owner (the merging
#' parties) -- and ONLY when `dynamicLiquidity = TRUE`. Every other bank's
#' liquidity shadow cost is held fixed across all counterfactual scenarios,
#' exactly as the legacy script never recomputes `pre_liq` for competitor
#' banks. This is what makes `dynamicLiquidity = FALSE` (the
#' "Competition-only" scenario) and `dynamicLiquidity = TRUE` (the "Full
#' Merger" scenario) differ ONLY in the merging parties' liquidity state,
#' not in every bank's -- the correct decomposition per
#' `design/ARCHITECTURE.md`'s uncertainty-delta requirement.
#'
#' Asset-weighted psi for a merging group, using TOTAL bank assets
#'
#' Reproduces `simulate_merger_exposure.R`'s `psi_rule == "asset_weighted"`
#' branch: `weighted.mean(psi[g], w = pmax(assets[g], 1))`, where `assets` is
#' TOTAL Call-Report bank assets (`create_stability_data.R:275-276`). A
#' red-team review (2026-09) found the migration had substituted
#' `liquidAssets + equity` for this weight -- a materially different,
#' undocumented quantity (see the `assets` slot roxygen note on
#' `BankMarket-class`). This falls back to that proxy ONLY if the caller did
#' not supply `data$assets` to `bank_fit()`, and warns explicitly rather than
#' silently substituting.
#'
#' @keywords internal
#' @noRd
.bank_asset_weighted_psi <- function(object, g) {
  a <- object@assets[g]
  if (any(is.na(a))) {
    warning(
      "psiRule = 'asset_weighted' is using liquidAssets + equity as a proxy for ",
      "total bank assets because data$assets was not supplied to bank_fit(). ",
      "This does NOT match simulate_merger_exposure.R's true asset-weighted psi ",
      "rule. Supply data$assets for legacy-faithful behavior.",
      call. = FALSE
    )
    a <- object@liquidAssets[g] + object@equity[g]
  }
  stats::weighted.mean(object@psi[g], w = pmax(a, 1))
}

#' @keywords internal
#' @noRd
.bank_pool_groups <- function(object, rowBank, psiRule) {
  owners <- object@ownerPost
  changed <- which(owners %in% owners[owners != object@ownerPre])
  lapply(split(changed, owners[changed]), function(g) {
    psi <- if (length(g) == 1L) object@psi[g] else switch(psiRule,
      acquirer = object@psi[g[1]], target = object@psi[g[length(g)]],
      min = min(object@psi[g]), asset_weighted = .bank_asset_weighted_psi(object, g),
      stop("Invalid psiRule: ", psiRule))
    list(banks = g, rows = which(rowBank %in% g), psi = psi)
  })
}

.bank_group_liquidity <- function(object, shares, weights, dynamicLiquidity, psiRule, groups = NULL) {
  lambda_L <- object@baseLambda_L
  lambda_D <- object@baseLambda_D
  sigma_W <- object@baseSigma_W
  penalty <- rep(NA_real_, length(sigma_W))

  if (!dynamicLiquidity) {
    return(list(lambda_L = lambda_L, lambda_D = lambda_D, sigma_W = sigma_W, penalty = penalty))
  }

  if (is.null(groups)) groups <- .bank_pool_groups(object, weights$rowBank, psiRule)
  for (group in groups) {
    g <- group$banks
    rows <- group$rows
    ## Reproduces simulate_merger_exposure.R's `liquidity_pressure_ab`:
    ##   calibrated_pressure[a] + calibrated_pressure[b]
    ##   + (expected_L_ab_at_current_rates - mean_L[a] - mean_L[b])
    ##   + (mean_D[a] + mean_D[b] - expected_D_ab_at_current_rates)
    expected_L_now <- sum(object@marketSize_L[rows] * shares$s_cond_L[rows] * shares$q1_L[rows])
    expected_D_now <- sum(object@marketSize_D[rows] * shares$s_cond_D[rows] * shares$q1_D[rows])
    liquidity_pressure_g <- sum(object@liquidityPressure[g]) +
      (expected_L_now - sum(object@baseMean_L[g])) +
      (sum(object@baseMean_D[g]) - expected_D_now)

    liq <- calc_portfolio_liquidity(
      market_size_L = object@marketSize_L[rows], market_size_D = object@marketSize_D[rows],
      s_cond_L = shares$s_cond_L[rows], s_cond_D = shares$s_cond_D[rows],
      outside_mu_L = shares$outside_mu_L[rows], outside_mu_D = shares$outside_mu_D[rows],
      phi_out_L = object@phiOut_L[rows], phi_out_D = object@phiOut_D[rows],
      equity = sum(object@equity[g]), liquid_assets = sum(object@liquidAssets[g]),
      liquidity_pressure = liquidity_pressure_g,
      psi = group$psi,
      market_id = object@marketID[rows]
    )
    lambda_L[g] <- liq$lambda_liq_L
    lambda_D[g] <- liq$lambda_liq_D
    penalty[g] <- liq$expected_liq_penalty
    sigma_W[g] <- liq$sigma_W
  }
  list(lambda_L = lambda_L, lambda_D = lambda_D, sigma_W = sigma_W, penalty = penalty)
}

#' @rdname BankMarket-methods
#' @export
setMethod(
  f = "calcMC",
  signature = "BankMarket",
  definition = function(object, preMerger = TRUE, dynamicLiquidity = FALSE, ...) {
    result <- .bank_mc(object, calcMargins(object, preMerger), preMerger, dynamicLiquidity)
    result$penalty <- NULL
    result
  }
)

.bank_mc <- function(object, margins, preMerger, dynamicLiquidity, groups = NULL) {

  if (preMerger) {
    lambda_L <- object@baseLambda_L
    lambda_D <- object@baseLambda_D
    sigma_W <- object@baseSigma_W
    penalty <- rep(NA_real_, length(sigma_W))
  } else {
    liq <- .bank_group_liquidity(object, margins$shares, margins$weights,
      dynamicLiquidity = dynamicLiquidity, psiRule = object@psiRule, groups = groups)
    lambda_L <- liq$lambda_L
    lambda_D <- liq$lambda_D
    penalty <- liq$penalty
    sigma_W <- liq$sigma_W
  }

  rowBank <- margins$weights$rowBank
  cost_L <- .bank_sum(margins$weights$pi_L * object@costRaw_L, rowBank)
  cost_D <- .bank_sum(margins$weights$pi_D * object@costRaw_D, rowBank)
  r_f_L <- .bank_sum(margins$weights$pi_L * object@riskFreeRate, rowBank)
  r_f_D <- .bank_sum(margins$weights$pi_D * object@riskFreeRate, rowBank)
  list(
    mc_L = r_f_L + cost_L + lambda_L, mc_D = r_f_D + cost_D - lambda_D,
    lambda_L = lambda_L, lambda_D = lambda_D, sigma_W = sigma_W,
    penalty = penalty, cost_L = cost_L, cost_D = cost_D, r_f_L = r_f_L, r_f_D = r_f_D,
    markup_L = margins$markup_L, markdown_D = margins$markdown_D
  )
}

## ---------------------------------------------------------------------
## calcPrices(): damped fixed-point solver + nleqslv Broyden fallback.
## Parity migration of solve_equilibrium_exposure() (SHA cc95e2e0). ONLY
## used for preMerger = FALSE -- preMerger = TRUE is observed data, not
## solved (see the "Key structural fact preserved" roxygen note above).
## ---------------------------------------------------------------------

.bank_equilibrium <- function(object, dynamicLiquidity, start = object@pricePre,
                              layout = .bank_layout(object)) {
  n <- length(object@labels)
  L <- seq_len(n)
  D <- n + L
  a <- layout$active
  active <- c(a, n + a)
  caps <- c(object@loanRateUpper, object@depositRateUpper)
  if (length(object@loanRateUpper) != 1L || length(object@depositRateUpper) != 1L ||
      any(!is.finite(caps) | caps <= 0) || anyNA(object@reoptimizing))
    stop("Bank rate caps must be positive finite scalars and reoptimizing flags must be known.")
  upper <- rep(caps, each = n)
  ctrl <- object@control.equ
  tol <- ctrl$tol %||% 1e-6
  limit <- ctrl$max_iter %||% 250L
  damping <- ctrl$damping %||% .5
  if (!is.finite(tol) || tol <= 0 || !is.finite(limit) || limit < 1 ||
      !is.finite(damping) || damping <= 0 || damping > 1) stop("Invalid bank solver controls.")
  labels <- c(paste0(object@labels, ":L"), paste0(object@labels, ":D"))
  groups <- if (dynamicLiquidity) .bank_pool_groups(object, layout$bank, object@psiRule)
  evaluations <- 0L
  evaluate <- function(r) {
    evaluations <<- evaluations + 1L
    shares <- .bank_calc_shares_row(object, r[L], r[D], layout)
    margins <- .bank_margins(object, shares, layout)
    mc <- .bank_mc(object, margins, FALSE, dynamicLiquidity, groups)
    base_L <- mc$mc_L + object@omega_L
    base_D <- mc$mc_D + object@omega_D
    target <- c(base_L + margins$markup_L, base_D - margins$markdown_D)
    gradient <- slope <- numeric(2L * n)
    # Marginal profits in quantity units, evaluated at the actual candidate.
    for (k in seq_along(layout$blocks)) {
      b <- layout$blocks[[k]]
      slope[b] <- abs(diag(margins$F_L[[k]]))
      slope[n + b] <- abs(diag(margins$F_D[[k]]))
      gradient[b] <- margins$F_L[[k]] %*% (r[b] - base_L[b]) + margins$Q_L[b]
      gradient[n + b] <- margins$F_D[[k]] %*% (base_D[b] - r[n + b]) - margins$Q_D[b]
    }
    quantity <- c(margins$Q_L, margins$Q_D)[active]
    if (any(!is.finite(quantity) | quantity <= 0))
      stop("Cannot certify a reoptimizing bank with zero or nonfinite quantity.")
    score <- numeric(2L * n)
    score[active] <- gradient[active] / quantity
    violation <- score
    lower_bound <- r <= 0
    upper_bound <- r >= upper
    violation[lower_bound] <- pmax(score[lower_bound], 0)
    violation[upper_bound] <- pmin(score[upper_bound], 0)
    feasible <- all(is.finite(r)) && all(r[active] >= 0 & r[active] <= upper[active])
    list(residual = if (feasible) max(c(0, abs(violation[active]))) else Inf, score = score,
         rate_step = gradient[active] / slope[active],
         target = pmax(0, pmin(upper, target)), mc = mc, shares = shares)
  }
  finish <- function(r, state, method, iterations) {
    list(rates = stats::setNames(r, labels), mc = state$mc, shares = state$shares,
         diagnostic = list(method = method, iterations = iterations, evaluations = evaluations,
           residual = state$residual, lower = labels[active[r[active] == 0]],
           upper = labels[active[r[active] == upper[active]]]))
  }
  r <- as.numeric(start)
  r[active] <- pmax(0, pmin(upper[active], r[active]))
  snap <- function(r) {
    lo <- active[r[active] <= min(tol, 1e-9)]
    hi <- active[upper[active] - r[active] <= min(tol, 1e-9)]
    r[lo] <- 0
    r[hi] <- upper[hi]
    r
  }
  best <- Inf
  best_rates <- r
  for (iter in seq_len(limit)) {
    state <- evaluate(r)
    if (is.finite(state$residual) && state$residual < best) {
      best <- state$residual
      best_rates <- r
    }
    if (is.finite(state$residual) && state$residual <= tol)
      return(finish(r, state, "fixed_point", iter))
    step <- state$target[active] - r[active]
    if (any(!is.finite(step)) || max(abs(step)) < tol * .01) break
    r[active] <- r[active] + damping * step
    r <- snap(r)
  }
  # First fix likely binding rates at their exact limits and solve the free
  # marginal-profit equations. The projected system below can release a bound
  # or discover a new one if that initial active set was incorrect.
  bounded <- function(x) pmax(0, pmin(upper[active], x))
  terminal <- r
  r <- best_rates
  state <- evaluate(r)
  total_iterations <- iter
  for (method in c("active_set", "projected_broyden", "projected_newton", "terminal_active_set", "profit_broyden")) {
    candidate <- if (method %in% c("terminal_active_set", "profit_broyden")) terminal else r
    free <- active
    active_set <- method %in% c("active_set", "terminal_active_set")
    if (active_set) {
      state <- evaluate(candidate)
      lo <- active[state$target[active] == 0 & state$score[active] <= 0]
      hi <- active[state$target[active] == upper[active] & state$score[active] >= 0]
      candidate[lo] <- 0
      candidate[hi] <- upper[hi]
      free <- setdiff(active, c(lo, hi))
    }
    residual <- function(x) {
      trial <- candidate
      trial[free] <- x
      if (active_set) return(evaluate(trial)$score[free])
      trial[active] <- bounded(x)
      tested <- evaluate(trial)
      step <- if (method == "profit_broyden") tested$score[active] else tested$rate_step
      x - bounded(trial[active] + step)
    }
    iterations <- 0L
    if (length(free)) {
      root <- tryCatch(nleqslv::nleqslv(candidate[free], residual,
        method = if (method == "projected_newton") "Newton" else "Broyden",
        control = list(maxit = limit, ftol = tol * .1, xtol = tol * .1)),
        error = function(e) NULL)
      if (is.null(root) || any(!is.finite(root$x))) next
      candidate[free] <- root$x
      iterations <- root$iter
    }
    total_iterations <- total_iterations + iterations
    candidate[active] <- bounded(candidate[active])
    candidate <- snap(candidate)
    state <- evaluate(candidate)
    if (is.finite(state$residual) && state$residual <= tol)
      return(finish(candidate, state, method, total_iterations))
    if (is.finite(state$residual) && state$residual < best) {
      best <- state$residual
      r <- candidate
    }
  }
  msg <- sprintf("Bank equilibrium failed the bounded Nash conditions (residual %.4g, tolerance %.4g).",
    best, tol)
  stop(structure(list(message = msg, call = NULL, residual = best,
    method = method, iterations = total_iterations, evaluations = evaluations),
    class = c("bank_equilibrium_error", "error", "condition")))
}

#' @rdname BankMarket-methods
#' @export
setMethod("calcPrices", "BankMarket", function(object, preMerger = TRUE,
                                              dynamicLiquidity = FALSE, ...) {
  if (preMerger) return(object@pricePre)
  .bank_equilibrium(object, dynamicLiquidity)$rates
})
