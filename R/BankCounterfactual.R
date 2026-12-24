# Convert the convenience row format to the same indexed arrays used by Stan.
# Rates and volumes retain caller units throughout the solver.
.bank_inputs <- function(data, panel) {
  if (!is.null(data$N)) {
    required <- c("row_id","bank_id","market_id","county_fips")
    if (!all(required %in% names(panel))) stop("Supply the matching processed panel with row_id, bank_id, market_id and county_fips.")
    labels <- as.character(seq_len(data$J))
    if (!is.null(panel$tophold)) {
      mapping <- unique(panel[c("bank_id","tophold")])
      if (anyDuplicated(mapping$bank_id) || anyDuplicated(mapping$tophold)) stop("Ambiguous holding-company IDs.")
      labels <- as.character(mapping$tophold[match(seq_len(data$J),mapping$bank_id)])
    }
    stopifnot(!anyNA(labels),length(data$total_assets)==data$G,
              all(is.finite(data$total_assets) & data$total_assets>0),
              all(is.finite(data$liquidity_pressure)))
    return(list(data=data,panel=panel,labels=labels))
  }
  labels <- sort(unique(as.character(data$bank_id)))
  markets <- sort(unique(as.character(data$market_id)))
  bank <- match(data$bank_id,labels)
  m <- match(data$market_id,markets)
  first <- match(seq_along(markets),m)
  bfirst <- match(seq_along(labels),bank)
  n <- length(bank)
  data$group_id <- data$group_id %||% data$bank_id
  groups <- rownames(data$Z_psi) %||% sort(unique(data$group_id))
  if (anyDuplicated(groups) || !setequal(groups,data$group_id)) stop("Z_psi rows disagree with treasury groups.")
  if (length(groups)!=length(labels) || anyDuplicated(data$group_id[bfirst]) ||
      any(data$group_id!=data$group_id[bfirst][bank])) stop("Supply one treasury group per bank.")
  by_bank <- function(x,field) {
    if (length(x)!=length(labels)) stop(field," requires one value per bank.")
    if (!is.null(names(x))) x <- x[labels]
    if (any(!is.finite(x))) stop("Missing or nonfinite ",field)
    as.numeric(x)
  }
  d <- data
  d$N <- n; d$M <- length(markets); d$G <- d$J <- length(labels)
  d$bank_id <- bank; d$market_id <- d$out_id <- m
  d$group_id <- bank; d$group_start <- bfirst; d$group_bank_id <- seq_along(labels)
  d$total_assets <- by_bank(data$assets,"assets")
  if (any(d$total_assets<=0)) stop("Total assets must be positive.")
  d$liquid_assets <- by_bank(data$liquid_assets,"liquid_assets")[bank]
  d$liquidity_pressure <- by_bank(data$liquidity_pressure,"liquidity_pressure")[bank]
  d$Z_psi <- data$Z_psi[match(data$group_id[bfirst],groups),,drop=FALSE]
  d$K_psi <- ncol(d$Z_psi); d$K_cost <- ncol(d$W_L)
  if (ncol(d$W_D)!=d$K_cost) stop("Loan and deposit cost matrices must have the same column count.")
  for (p in c("L","D")) {
    h <- paste0("H_out_",p); iv <- paste0("out_iv_",p)
    d[[h]] <- data[[h]][first,,drop=FALSE]; d[[iv]] <- data[[iv]][first]
    if (!isTRUE(all.equal(unname(data[[h]]),unname(d[[h]][m,,drop=FALSE]))) ||
        any(data[[iv]]!=d[[iv]][m])) stop("Outside covariates must be constant within market.")
    d[[paste0("K_out_",p)]] <- ncol(d[[h]])
  }
  d$market_state_region_id <- data$market_state_region_id[first]
  if (any(d$market_state_region_id[m]!=data$market_state_region_id)) stop("Inconsistent market state.")
  d$R_state <- max(d$market_state_region_id)
  d$balance_scale <- data$balance_scale %||% 1
  d$rate_scale <- data$rate_scale %||% 1
  d$rho_out_L <- data$rho_out_L %||% 1; d$rho_out_D <- data$rho_out_D %||% 1
  d$use_liquidity <- data$use_liquidity %||% 1L
  d$K_quad_single_market <- data$K_quad_single_market %||% 20L
  d$liquidity_wedge_mode <- data$liquidity_wedge_mode %||% 2L
  d$use_conditional_supply_derivative <- data$use_conditional_supply_derivative %||% 0L
  panel <- data.frame(row_id=seq_len(n),bank_id=bank,market_id=m,
                      county_fips=data$county_fips %||% markets[m])
  if (!is.null(data$year)) {
    year <- unique(data$year)
    if (length(year)!=1L || !is.finite(year)) stop("Supply one evaluation year.")
    panel$year <- year
  }
  list(data=d,panel=panel,labels=labels)
}

#' Fit the bank liquidity model from supplied parameter draws
#'
#' The model follows \insertCite{bankLiquidity;textual}{financial}.
#'
#' @references \insertAllCited{}
#' @param parameters Named point estimates, a matrix or data frame of draws,
#'   or a CmdStan fit. Supply gamma_kappa for the asset-scaled shortfall cost.
#' @param data Selected-year Stan data from stability. Alternatively use one
#'   row per bank and county with conditional shares, market sizes, rates,
#'   outside and cost covariates, state and group IDs, and bank-level assets,
#'   liquid_assets and liquidity_pressure. Row-format rates default to decimals
#'   and balances to dollars. rate_scale and balance_scale specify other units.
#' @param draw_ids Optional row positions within the input posterior.
#' @param storage Cache demand primitives or derive them per simulation.
#' @param panel For indexed Stan data, supply `row_id` matching the Stan row
#'   number, `bank_id`, `market_id` and `county_fips`. Optional `tophold`
#'   maps bank IDs one-to-one to holding-company labels.
#' @details For row data omit `N`. Supply `bank_id`, `market_id`,
#' `market_state_region_id`, `r_f` and, for each suffix `L` (loans) and
#' `D` (deposits), `s_cond_L`, `market_size_L`, `r_L`, `W_L`, `H_out_L`
#' and `out_iv_L` with the corresponding deposit fields. The two cost matrices
#' must have equal column counts. Outside covariates and state IDs are constant
#' within market. Supply `Z_psi` by treasury group (one per bank, `group_id`
#' defaults to `bank_id`). Name `assets`, `liquid_assets` and
#' `liquidity_pressure` by bank or use sorted bank order. Indexed Stan data
#' include `N` and use positive `total_assets` by group in place of `assets`.
#'
#' For each suffix supply scalars `alpha_bar_L`, `sigma_alpha_state_L`,
#' `alpha_out_L`, `log_phi_bar_L` and their deposit counterparts. Supply
#' `alpha_state_raw_L` by state, `theta_out_L` by outside covariate and
#' `eta_L` by cost covariate, likewise for deposits. Supply `gamma_kappa`
#' by column of `Z_psi`. Omit zero-length vectors. Index from one as in
#' `theta_out_L[1]` or `theta_out_L.1`; a scalar name suffices for length one.
#' See `vignette("bank-liquidity-merger", package = "financial")`.
#' @return A BankFit. Simulate the fit with a pair of holding-company IDs.
#' @export
bank_fit <- function(parameters,data,draw_ids=NULL,storage=c("cached","compact"),panel=NULL) {
  inputs <- .bank_inputs(data,panel)
  storage <- match.arg(storage)
  draws <- normalize_bank_draws(parameters,inputs$data,draw_ids)
  if (!any(grepl("^gamma_kappa($|\\[|\\.)",colnames(draws$values))))
    stop("Supply gamma_kappa from the current bank model.")
  cache <- if (storage=="cached") lapply(seq_len(nrow(draws$values)),function(i)
    tryCatch(derive_stan_primitives(bank_draw_row(draws$values,i),inputs$data),error=identity))
  new("BankFit",spec=list(family="bank",conduct="nash-in-rates"),model=NULL,
      observed=inputs,parameters=list(draws=draws$values,primitives=cache),
      diagnostics=list(status="ready",draw_info=draws$info,n_draws=nrow(draws$values),storage=storage))
}

#' Simulate a bank merger under common ownership with separate or pooled treasuries
#'
#' @param object A BankFit.
#' @param ownerPost Bank ownership vector in label order or named by bank ID.
#' @param pair Alternative to ownerPost. Buyer and target labels in order.
#' @param county Use county-specific pricing within the merger footprint.
#' @param exposure Minimum footprint exposure for repricing rivals.
#' @param min_volume Minimum rival volume in dollars.
#' @param history Optional data frame of participation innovations with
#'   `county`, `year`, `L` and `D`. Supply one finite pair per county and
#'   year for at least three common prior years across included counties.
#'   Supply numeric county codes matching `county_fips` and one evaluation
#'   `year` in row data or the Stan panel.
#' @details Merge exactly two distinct banks using either `pair` or
#' `ownerPost`. The solver bounds rates from zero to 25% for loans and
#' 20% for deposits, expanding each interval to include its baseline rate.
#' @param mc.cores Number of parallel draws on platforms with fork support.
#' @param ... Reserved.
#' @return The fit with a representative BankMarket, draw-level paper tables,
#'   posterior summaries and source draw IDs in diagnostics.
#' @name BankFit-lifecycle
#' @aliases simulate,BankFit-method
#' @export
setMethod("simulate","BankFit",function(object,ownerPost=NULL,mc.cores=1L,...,
              pair=NULL,county=FALSE,exposure=.5,min_volume=1e9,history=NULL) {
  if (...length()) stop("Unexpected bank simulation arguments.")
  inputs <- object@observed
  labels <- inputs$labels
  if (!is.null(ownerPost)) {
    if (!is.null(pair)) stop("Supply only one of pair and ownerPost.")
    if (!is.null(names(ownerPost))) {
      if (anyDuplicated(names(ownerPost)) || !setequal(names(ownerPost),labels))
        stop("Name ownerPost once for each bank in the sample.")
      ownerPost <- ownerPost[labels]
    }
    if (length(ownerPost)!=length(labels) || anyNA(ownerPost)) stop("Invalid ownerPost.")
    merged <- duplicated(ownerPost) | duplicated(ownerPost,fromLast=TRUE)
    pair <- labels[merged]
  }
  ids <- match(as.character(pair),labels)
  if (length(ids)!=2L || anyNA(ids) || anyDuplicated(ids)) stop("Specify a buyer and a distinct target in this sample.")
  if (!is.null(history)) {
    year <- unique(inputs$panel$year)
    if (length(year)!=1L || !is.finite(year)) stop("Historical shocks require a single evaluation year.")
    fips <- suppressWarnings(as.integer(as.character(inputs$panel$county_fips)))
    if (anyNA(fips)) stop("Historical shocks require numeric county_fips in the panel.")
    history <- history[history$year<year,,drop=FALSE]
  }
  n <- object@diagnostics$n_draws
  if (length(mc.cores)!=1 || !is.finite(mc.cores) || mc.cores<1 || mc.cores!=floor(mc.cores)) stop("Invalid mc.cores.")
  run <- function(i) tryCatch({
    par <- bank_draw_row(object@parameters$draws,i)
    prim <- object@parameters$primitives[[i]]
    if (inherits(prim,"error")) stop(prim)
    game <- prepare_merger_game(inputs$data,inputs$panel,par,ids,county,exposure,min_volume,history,prim)
    result <- solve_bank_merger(game,ids)
    tables <- merger_tables(result,ids)
    list(tables=tables,result=if(i==1L) result)
  },error=identity)
  draws <- if(mc.cores>1 && .Platform$OS.type!="windows")
    parallel::mclapply(seq_len(n),run,mc.cores=min(n,mc.cores),mc.set.seed=FALSE) else lapply(seq_len(n),run)
  ok <- !vapply(draws,inherits,logical(1),"error")
  if (n==1 && !ok) stop(draws[[1]])
  info <- object@diagnostics$draw_info
  object@diagnostics$failures <- cbind(info[!ok,,drop=FALSE],
    message=vapply(draws[!ok],conditionMessage,character(1)))
  object@diagnostics$status <- if(all(ok)) "completed" else if(any(ok)) "partial" else "failed"
  object@diagnostics$counterfactual <- NULL
  object@diagnostics$representative_draw <- NULL
  object@model <- NULL
  if (!all(ok)) warning(sum(!ok)," of ",n," bank draws failed.")
  if (!any(ok)) return(object)
  first <- which(ok)[1]
  result <- draws[[first]]$result
  if (is.null(result)) {
    par <- bank_draw_row(object@parameters$draws,first)
    result <- solve_bank_merger(prepare_merger_game(inputs$data,inputs$panel,par,ids,county,
                                   exposure,min_volume,history),ids)
  }
  object@diagnostics$representative_draw <- info$row[first]
  rows <- result$game$rows
  active <- match(seq_along(result$game$instrument_bank),rows$i)
  instruments <- labels[result$game$instrument_bank]
  if (county) instruments <- paste(instruments,rows$market[active],sep="/")
  object@model <- suppressWarnings(new("BankMarket",result=result,labels=instruments,
    ownerPre=as.character(rows$bank[active]),ownerPost=as.character(ifelse(rows$bank[active]==ids[2],ids[1],rows$bank[active])),
    pricePre=result$pre$rates,pricePost=result$full$rates))
  tables <- lapply(names(draws[[first]]$tables),function(kind) {
    do.call(rbind,lapply(which(ok),function(i) {
      tbl <- draws[[i]]$tables[[kind]]
      cbind(info[rep(i,nrow(tbl)),,drop=FALSE],tbl)
    }))
  })
  names(tables) <- names(draws[[first]]$tables)
  summarize_finite <- function(f) function(x) {
    x <- x[is.finite(x)]
    if (length(x)) f(x) else NA_real_
  }
  statistics <- lapply(list(mean=mean,sd=stats::sd,
    q05=function(x) stats::quantile(x,.05,names=FALSE),q50=stats::median,
    q95=function(x) stats::quantile(x,.95,names=FALSE)),summarize_finite)
  summary <- lapply(tables,function(tbl) {
    value <- setdiff(names(tbl)[vapply(tbl,is.numeric,logical(1))],names(info))
    keys <- setdiff(names(tbl),c(value,names(info)))
    dplyr::summarise(dplyr::group_by(tbl,dplyr::across(dplyr::all_of(keys))),
      dplyr::across(dplyr::all_of(value),statistics),.groups="drop")
  })
  object@diagnostics$counterfactual <- list(pair=pair,draws=tables,summary=summary,
                                             requested=n,completed=sum(ok))
  object
})
