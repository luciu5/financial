# The same bank profit and treasury cost drive footprint and county pricing.
beta_quadrature <- function(mean, precision, count) {
  a <- mean * precision
  b <- (1 - mean) * precision
  jac <- matrix(0, count, count)
  jac[1, 1] <- mean
  if (count > 1L) {
    n <- seq_len(count - 1L)
    u <- 2*n + precision - 2
    diag(jac)[n + 1L] <- (1 + (a-b)*(precision-2)/(u*(u+2))) / 2
    h <- numeric(length(n))
    h[1] <- sqrt(mean*(1-mean)/(1+precision))
    j <- n[-1]
    h[j] <- sqrt(j*(j+a-1)*(j+b-1)*(j+precision-2)/((u[j]+1)*(u[j]-1))) / u[j]
    jac[cbind(n, n+1L)] <- jac[cbind(n+1L, n)] <- h
  }
  eg <- eigen(jac, symmetric = TRUE)
  list(nodes = pmin(1, pmax(0, eg$values)), weights = eg$vectors[1, ]^2)
}

# Integer keys can be sparse, including when a bank is absent from a county.
group_sum <- function(x, key, size) {
  z <- rowsum(x, key, reorder = FALSE)
  out <- numeric(size)
  out[as.integer(rownames(z))] <- z[, 1]
  out
}

participation_law <- function(mu, phi, K, historical_ranks = NULL) {
  if (!is.null(historical_ranks)) {
    nodes <- matrix(qbeta(historical_ranks, (1-mu)*phi, mu*phi), nrow = length(mu))
    return(list(log_odds = qlogis(nodes), weight = matrix(1/ncol(nodes), nrow(nodes), ncol(nodes))))
  }
  rules <- Map(beta_quadrature, 1-mu, phi, MoreArgs = list(count = K))
  list(log_odds = qlogis(do.call(rbind, lapply(rules, "[[", "nodes"))),
       weight = do.call(rbind, lapply(rules, "[[", "weights")))
}

rate_demand <- function(side, delta, market) {
  # Normalize the conditional logits by market and tilt each baseline state.
  u <- log(side$a) + side$alpha * delta
  maximum <- as.numeric(tapply(u, market, max))
  numerator <- exp(u - maximum[market])
  denom <- group_sum(numerator, market, length(maximum))
  inside <- plogis(side$law$log_odds + side$rho * (log(denom) + maximum))
  weight <- side$law$weight
  m1 <- rowSums(weight*inside)
  centered <- inside - m1
  list(a = numerator/denom[market], I = inside, weight = weight, m1 = m1,
       m2 = rowSums(weight*inside^2), var = rowSums(weight*centered^2),
       cov12 = rowSums(weight*centered*(inside^2)))
}

make_rate_game <- function(rows, banks, active, county, options, history = NULL) {
  stopifnot(nrow(rows) == length(active), any(active), all(banks$assets > 0),
            !anyDuplicated(rows[c("bank","market")]))
  rows$m <- match(rows$market, sort(unique(rows$market)))
  market_rows <- match(seq_len(max(rows$m)), rows$m)
  active_banks <- unique(rows$bank[active])
  keys <- if (county) paste(rows$bank, rows$market) else as.character(rows$bank)
  instrument <- match(keys, unique(keys[active]))
  n <- max(instrument, na.rm = TRUE)
  first <- match(seq_len(n), instrument)
  # For county pricing, a bank's other counties still enter its treasury.
  rows$i <- ifelse(active & !is.na(instrument), instrument, 0L)
  side <- function(p) {
    get <- function(s) rows[[paste0(s,p)]]
    mu <- get("mu")[market_rows]
    phi <- get("phi")[market_rows]
    ranks <- if (!is.null(history)) history[[p]][as.character(rows$market[market_rows]),,drop=FALSE]
    list(a = get("a"), alpha = get("alpha"), N = get("N"), rate = get("r"),
         # Profit contributions are (rL - unitL)*QL and (unitD - rD)*QD.
         unit = get("unit"), rho = options[[paste0("rho",p)]],
         law = participation_law(mu, phi, options$K, ranks))
  }
  sides <- list(L = side("L"), D = side("D"))
  base <- lapply(sides, function(s) rate_demand(s, numeric(nrow(rows)), rows$m))
  banks <- banks[match(active_banks, banks$bank), ,drop=FALSE]
  stopifnot(!anyNA(banks$bank))
  for (p in c("L","D")) {
    q <- sides[[p]]$N * base[[p]]$a * base[[p]]$m1[rows$m]
    banks[[paste0("Q",p)]] <- as.numeric(tapply(q,rows$bank,sum)[as.character(banks$bank)])
  }
  list(rows=rows, banks=banks, instrument_bank=rows$bank[first], sides=sides,
       base_rates=c(sides$L$rate[first], sides$D$rate[first]), options=options,
       history=!is.null(history), residual=rep(0,2*n))
}

# Cost, and derivatives with respect to the coefficients on I and I^2 in
# d(volume)/dr. Columns refer to local markets in the treasury footprint.
treasury_scores <- function(cL, cD, L, D, indexes, bank, hybrid, joint) {
  subset_law <- function(s) lapply(s[c("I","weight","m1","var","cov12")],
    function(x) if (is.matrix(x)) x[indexes,,drop=FALSE] else x[indexes])
  L <- subset_law(L)
  D <- subset_law(D)
  offset <- sum(bank$pressure - bank$buffer - bank$QL + bank$QD)
  assets <- sum(bank$assets)
  scale <- weighted.mean(bank$kappa, bank$assets) / assets
  gap <- offset + sum(cL*L$m1 - cD*D$m1)
  variance <- sum(cL^2*L$var + cD^2*D$var)
  if (joint || (hybrid && length(indexes) == 1L)) {
    if (joint) {
      gap_draw <- offset + colSums(cL*L$I - cD*D$I)
      weights <- rep(1/ncol(L$I), ncol(L$I))
      variance <- sum(weights*(gap_draw-gap)^2)
      excess <- pmax(gap_draw,0)
      score <- function(I) cbind(as.vector(I %*% (weights*excess)), as.vector((I^2) %*% (weights*excess)))
      scoreL <- score(L$I)
      scoreD <- -score(D$I)
    } else {
      gap_draw <- offset + outer(cL*as.numeric(L$I), cD*as.numeric(D$I), "-")
      weights <- outer(as.numeric(L$weight),as.numeric(D$weight))
      excess <- pmax(gap_draw,0)
      w <- weights * excess
      scoreL <- matrix(c(sum(rowSums(w)*L$I), sum(rowSums(w)*L$I^2)),1)
      scoreD <- -matrix(c(sum(colSums(w)*D$I), sum(colSums(w)*D$I^2)),1)
    }
    cost <- scale*sum(weights*excess^2)/2
    tail <- sum(weights*(gap_draw>0))
  } else {
    sd <- sqrt(variance)
    tail <- if (sd > 0) pnorm(gap/sd) else as.numeric(gap>0)
    excess <- if (sd > 0) gap*tail + sd*dnorm(gap/sd) else max(gap,0)
    cost <- scale*(variance*tail + gap*excess)/2
    normal_score <- function(s, exposure, sign) {
      cbind(sign*excess*s$m1 + tail*exposure*s$var,
            sign*excess*rowSums(s$weight*s$I^2) + tail*exposure*s$cov12)
    }
    scoreL <- normal_score(L,cL,1)
    scoreD <- normal_score(D,cD,-1)
  }
  list(cost=cost, sd=sqrt(variance), gap=gap, tail=tail, L=scale*scoreL, D=scale*scoreD)
}

evaluate_rates <- function(game, rates, owner, treasury) {
  rows <- game$rows
  n <- length(game$instrument_bank)
  m <- rows$m
  M <- max(m)
  active <- rows$i>0L
  groups <- game$banks$bank
  demand <- quantities <- margin <- list()
  rate_vector <- function(x) ifelse(active, c(0,x)[rows$i+1L], 0)
  name <- c("L","D")
  for (k in 1:2) {
    p <- name[k]
    ix <- seq_len(n)+(k-1)*n
    s <- game$sides[[p]]
    r <- s$rate + rate_vector(rates[ix]-game$base_rates[ix])
    demand[[p]] <- rate_demand(s,r-s$rate,m)
    q <- demand[[p]]
    quantities[[p]] <- s$N*q$a*q$m1[m]
    margin[[p]] <- (if (k==1) 1 else -1)*(r-s$unit-rate_vector(game$residual[ix]))
  }

  grad <- diagQ <- volume <- numeric(2*n)
  profits <- setNames(numeric(length(unique(owner))),unique(owner))
  costs <- list()
  cost_grad <- numeric(2*n)
  for (o in unique(owner)) {
    own <- rows$bank %in% groups[owner==o]
    instruments <- which(active & own)
    idx <- rows$i[instruments]
    for (k in 1:2) {
      p <- name[k]; s <- game$sides[[p]]; d <- demand[[p]]
      total_margin <- group_sum((s$N*d$a*margin[[p]])[own],m[own],M)
      i <- instruments; mi <- m[i]; ai <- d$a[i]; z <- s$alpha[i]*ai
      h <- (1-s$rho)*d$m1[mi] + s$rho*d$m2[mi]
      marginal <- z*(s$N[i]*margin[[p]][i]*d$m1[mi] - total_margin[mi]*h)
      sign <- if(k==1) 1 else -1
      ix <- (k-1)*n+seq_len(n)
      volume[ix] <- volume[ix]+group_sum(quantities[[p]][i],idx,n)
      grad[ix] <- grad[ix]+group_sum(sign*quantities[[p]][i]+marginal,idx,n)
      diagQ[ix] <- diagQ[ix]+group_sum(z*s$N[i]*(d$m1[mi]-ai*h),idx,n)
      profits[as.character(o)] <- profits[as.character(o)] + sum(quantities[[p]][own]*margin[[p]][own])
    }
    for(t in unique(treasury[owner==o])) {
      bank <- game$banks[treasury==t,,drop=FALSE]
      member <- rows$bank %in% bank$bank
      markets <- sort(unique(m[member]))
      exposure <- lapply(name,function(p)
        group_sum((game$sides[[p]]$N*demand[[p]]$a)[member],m[member],M))
      liq <- treasury_scores(exposure[[1]][markets], exposure[[2]][markets],
        demand$L,demand$D,markets,bank, game$options$hybrid, game$history)
      costs[[as.character(t)]] <- liq
      profits[as.character(o)] <- profits[as.character(o)] - liq$cost
      i <- instruments[m[instruments] %in% markets]
      for(k in 1:2) {
        p <- name[k]; s <- game$sides[[p]]; d <- demand[[p]]
        ai <- d$a[i]; z <- s$alpha[i]*ai; c <- exposure[[k]][m[i]]
        u <- z*(member[i]*s$N[i]-(1-s$rho)*c)
        v <- -z*s$rho*c
        sc <- liq[[p]][match(m[i],markets),,drop=FALSE]
        ix <- (k-1)*n + seq_len(n)
        cost_grad[ix] <- cost_grad[ix] + group_sum(u*sc[,1]+v*sc[,2],rows$i[i],n)
      }
    }
  }
  list(gradient=grad-cost_grad, cost_gradient=cost_grad, profit=profits,
       costs=costs, diagQ=diagQ, volume=volume, quantities=quantities, demand=demand, rates=rates)
}

solve_bank_merger <- function(game, pair) {
  bank <- game$banks$bank
  owner <- ifelse(bank==pair[2],pair[1],bank)
  pre <- evaluate_rates(game,game$base_rates,bank,bank)
  n <- length(game$instrument_bank)
  sign <- rep(c(1,-1),each=n)
  if (any(!is.finite(pre$diagQ) | pre$diagQ == 0)) stop("Unidentified rate instrument at baseline.")
  game$residual <- pre$gradient/(sign*pre$diagQ)
  pre <- evaluate_rates(game,game$base_rates,bank,bank)
  pooled <- evaluate_rates(game,game$base_rates,owner,owner)
  solve <- function(treasury, start) {
    # Projected FOCs also permit an optimum at an existing rate bound.
    upper <- pmax(game$base_rates, rep(game$options$rate_scale*c(.25,.20),each=n))
    lower <- pmin(game$base_rates, 0)
    fixed_point <- function(x) {
      value <- evaluate_rates(game,x,owner,treasury)
      adjustment <- value$gradient / abs(value$diagQ)
      pmin(upper,pmax(lower, x + adjustment)) - x
    }
    x <- start
    for(it in 1:120) {
      dx <- fixed_point(x)
      if (all(is.finite(dx)) && max(abs(dx)) < 1e-7) break
      if (any(!is.finite(dx))) stop("Nonfinite owner profit gradient.")
      x <- x + 0.5*dx
    }
    if (max(abs(fixed_point(x))) >= 1e-7) {
      fit <- nleqslv::nleqslv(x,fixed_point,method="Broyden",control=list(ftol=1e-9))
      x <- fit$x
    }
    error <- max(abs(fixed_point(x)))
    if (!is.finite(error) || error >= 1e-7) stop("Equilibrium projected FOC residual: ",error)
    result <- evaluate_rates(game,x,owner,treasury)
    result$error <- error
    result
  }
  comp <- solve(bank,game$base_rates)
  full <- solve(owner,comp$rates)
  cost <- function(result,ids) sum(vapply(result$costs[as.character(ids)], "[[", numeric(1),"cost"))
  before <- cost(pre,pair)
  saving <- c(fixed=before-cost(pooled,pair[1]), competition=before-cost(comp,pair),
              full=before-cost(full,pair[1]))
  dollars <- saving*game$options$balance_scale/game$options$rate_scale
  assets <- sum(game$banks$assets[match(pair,bank)])*game$options$balance_scale
  list(pre=pre,pooled=pooled,comp=comp,full=full,game=game,saving_dollars=dollars,
       saving_bps=1e4*dollars/assets,merged_assets=assets)
}

prepare_merger_game <- function(data, panel, params, pair, county=FALSE, exposure=.5,
                                min_volume=1e9, history=NULL, primitives=NULL) {
  if (identical(pair[1],pair[2]) || !all(pair %in% data$bank_id)) stop("Invalid merger bank IDs.")
  if (is.null(primitives)) primitives <- derive_stan_primitives(params,data)
  kappa <- bank_param_vector(params,"gamma_kappa",data$K_psi)
  # Repeated observations for a bank/county share both the rate and the shock.
  # Conditional shares add. Bank and market IDs in Stan are independent indices.
  order <- match(seq_len(data$N),panel$row_id)
  stopifnot(!anyNA(order),all(panel$bank_id[order]==data$bank_id),
            all(panel$market_id[order]==data$market_id))
  x <- data.frame(bank=data$bank_id, market=data$out_id, county=panel$county_fips[order],
                  g=data$group_id, aL=data$s_cond_L,aD=data$s_cond_D,
                  NL=data$market_size_L,ND=data$market_size_D,rL=data$r_L,rD=data$r_D,
                  muL=primitives$outside_mu_L[data$out_id],muD=primitives$outside_mu_D[data$out_id],
                  phiL=primitives$phi_out_L[data$market_id],phiD=primitives$phi_out_D[data$market_id],
                  alphaL=primitives$alpha_L[data$market_id],alphaD=primitives$alpha_D[data$market_id],
                  unitL=data$r_f+as.vector(data$W_L %*% bank_param_vector(params,"eta_L",data$K_cost)),
                  unitD=data$r_f+as.vector(data$W_D %*% bank_param_vector(params,"eta_D",data$K_cost)))
  id <- paste(x$bank,x$market)
  j <- !duplicated(id)
  key <- match(id,id[j])
  shares <- rowsum(x[c("aL","aD")],key,reorder=FALSE)
  x <- x[j,]
  x$aL <- shares[,1]; x$aD <- shares[,2]
  # Enforce exact unit mass within each retained county (ingest clips boundary shares).
  x$aL <- x$aL/as.numeric(tapply(x$aL,x$market,sum)[as.character(x$market)])
  x$aD <- x$aD/as.numeric(tapply(x$aD,x$market,sum)[as.character(x$market)])
  footprint <- x$market %in% x$market[x$bank %in% pair]
  volume <- x$NL*x$aL+x$ND*x$aD
  local <- tapply(volume*footprint,x$bank,sum)
  threshold <- exposure
  repeat {
    selected <- union(pair,as.integer(names(local)[local >= min_volume/data$balance_scale &
                                          local/tapply(volume,x$bank,sum)>=threshold]))
    active <- if(county) footprint else x$bank %in% selected
    if (county || length(unique(x$market[active]))<=1000) break
    if (threshold>=1) break  # A merging party always retains its full footprint.
    threshold <- min(1,threshold+.10)
  }
  strategic <- unique(x$bank[active])
  keep <- x$market %in% x$market[x$bank %in% strategic]
  banks <- data.frame(bank=data$group_bank_id,assets=data$total_assets,
                      pressure=data$liquidity_pressure[data$group_start],
                      buffer=data$liquid_assets[data$group_start],
                      kappa=if(data$use_liquidity==1) exp(20*tanh(as.vector(data$Z_psi %*% kappa)/20)) else 0)
  stopifnot(!anyDuplicated(banks$bank))
  if (!is.null(history)) history <- history_for_markets(history,x[keep,c("market","county")])
  options <- list(K=data$K_quad_single_market, hybrid=data$liquidity_wedge_mode==2L,
                  rate_scale=data$rate_scale,balance_scale=data$balance_scale,
                  rhoL=if(data$use_conditional_supply_derivative==1) 0 else data$rho_out_L,
                  rhoD=if(data$use_conditional_supply_derivative==1) 0 else data$rho_out_D)
  make_rate_game(x[keep,],banks,active[keep],county,options,history)
}

merger_tables <- function(result,pair) {
  g <- result$game
  r <- g$rows; opts <- g$options
  rate <- function(value, p, bank, weights=value) {
    take <- r$bank==bank
    idx <- r$i[take]; k <- if(p=="L") 0L else length(g$instrument_bank)
    change <- c(0,(value$rates-g$base_rates)[k+seq_along(g$instrument_bank)])[idx+1L]
    weighted.mean(g$sides[[p]]$rate[take]+change,weights$quantities[[p]][take])*100/opts$rate_scale
  }
  rates <- do.call(rbind,lapply(c("L","D"),function(p) do.call(rbind,lapply(1:2,function(j) {
    bank <- pair[j]
    q <- function(s) sum(s$quantities[[p]][r$bank==bank])*opts$balance_scale/1e9
    data.frame(Product=paste("Bank",LETTERS[j],if(p=="L") "Loans" else "Deposits"),
      Pre_Rate=rate(result$pre,p,bank),Comp_Rate=rate(result$comp,p,bank),
      Full_Rate=rate(result$full,p,bank),Pre_Volume_B=q(result$pre),Full_Volume_B=q(result$full))
  }))))
  rates$Comp_Delta_pp <- rates$Comp_Rate-rates$Pre_Rate
  rates$Full_Delta_pp <- rates$Full_Rate-rates$Pre_Rate
  rates$RiskPooling_Offset_pp <- rates$Full_Rate-rates$Comp_Rate
  rates$Volume_Delta_Pct <- 100*(rates$Full_Volume_B/rates$Pre_Volume_B-1)
  liq <- function(s,bank) s$costs[[as.character(bank)]]
  metric <- function(x) c(x$cost*opts$balance_scale/opts$rate_scale,x$sd*opts$balance_scale/1e9,x$tail)
  liquidity <- data.frame(Metric=c("Annual expected shortfall cost (USD)","Portfolio SD (billion USD)",
                                   "Shortfall probability"),Pre_A=metric(liq(result$pre,pair[1])),
        Pre_B=metric(liq(result$pre,pair[2])),Pooled_At_Observed_Rates=metric(liq(result$pooled,pair[1])),
        Post_Merged=metric(liq(result$full,pair[1])))
  liquidity$Change <- liquidity$Post_Merged-liquidity$Pooled_At_Observed_Rates
  comparison <- do.call(rbind,lapply(c("competition","full"),function(s) {
    post <- if(s=="full") result$full else result$comp
    delta <- unlist(lapply(c("L","D"),function(p) vapply(pair,function(bank)
      rate(post,p,bank,result$pre)-rate(result$pre,p,bank),numeric(1))))
    harm <- delta*rates$Pre_Volume_B/100
    q <- rates$Pre_Volume_B
    savings <- unname(result$saving_dollars[s])/1e9
    borrower <- sum(harm[1:2]); depositor <- sum(harm[3:4])
    data.frame(Scenario=if(s=="full") "Liquidity+Competition" else "Competition-only",
      Loan_Rate_Effect_bps=100*weighted.mean(delta[1:2],q[1:2]),
      Deposit_Rate_Effect_bps=100*weighted.mean(delta[3:4],q[3:4]),
      Borrower_Price_Harm_B=borrower,Depositor_Price_Harm_B= -depositor,
      Customer_Price_Incidence_B=depositor-borrower,
      Combined_Customer_Price_Harm_bps=1e4*(borrower-depositor)/sum(q),
      Liquidity_Private_Benefit_B=savings, Customer_Incidence_Plus_Treasury_Savings_B=depositor-borrower+savings,
      Fixed_Rate_Pooling_Savings_USD=if(s=="full") unname(result$saving_dollars["fixed"]) else 0,
      Repriced_Treasury_Savings_USD=unname(result$saving_dollars[s]),
      Break_Even_Cost_bps=unname(result$saving_bps[s]))
  }))
  delta <- comparison[2,];delta$Scenario <- "Liquidity+Competition minus Competition-only"
  delta[-1] <- comparison[2,-1]-comparison[1,-1]
  comparison <- rbind(comparison,delta)
  market <- intersect(r$market[r$bank==pair[1]],r$market[r$bank==pair[2]])
  hhi <- vapply(market,function(m) {
    i <- r$market==m
    s <- result$full$demand$D$a[i]
    pre <- sum((100*result$pre$demand$D$a[i])^2)
    post <- sum((100*tapply(s,ifelse(r$bank[i]==pair[2],pair[1],r$bank[i]),sum))^2)
    separate <- sum((100*s)^2)
    c(pre,post,post-pre,separate,separate-pre)
  },numeric(5))
  hhi_summary <- data.frame(Metric=c("Pre-Merger HHI","Post-Merger HHI (Consolidated)",
    "Delta HHI (Consolidated)","Post-Merger HHI (Separate Shares)","Delta HHI (Separate Shares)"))
  for(f in c("mean","median","min","max")) hhi_summary[[tools::toTitleCase(f)]] <-
    if(length(market)) apply(hhi,1,match.fun(f)) else rep(NA_real_,5)
  diagnostics <- data.frame(Scenario=c("Competition-Only","Full-Merger"),
            Metric="Max projected rate FOC residual",Value=c(result$comp$error,result$full$error))
  list(rates=rates,liquidity=liquidity,comparison=comparison,hhi=hhi_summary,diagnostics=diagnostics)
}

history_for_markets <- function(history, map) {
  map <- unique(map)
  map$county <- as.integer(as.character(map$county))
  history$county <- as.integer(as.character(history$county))
  map <- map[order(map$market),]
  stopifnot(!anyDuplicated(map$market))
  h <- history[history$county %in% map$county & is.finite(history$L) & is.finite(history$D),]
  if (anyDuplicated(h[c("county","year")])) stop("Repeated county-year innovation.")
  years <- sort(unique(h$year))
  years <- years[table(factor(h$year,levels=years)) == nrow(map)]
  if (length(years)<3) stop("Historical dependence requires at least three common prior innovation years.")
  blocks <- 16L
  # A stratified empirical copula. County-specific permutations randomize ties
  # and the unobserved order inside each annual rank interval reproducibly.
  had_seed <- exists(".Random.seed",.GlobalEnv,inherits=FALSE)
  if (had_seed) saved_seed <- .GlobalEnv$.Random.seed
  on.exit(if(had_seed) assign(".Random.seed",saved_seed,.GlobalEnv) else
    rm(list=".Random.seed",envir=.GlobalEnv))
  rule <- function(p) {
    scores <- matrix(NA_real_,nrow(map),length(years)*blocks,dimnames=list(map$market,NULL))
    for(i in seq_len(nrow(map))) {
      z <- h[h$county==map$county[i],]
      set.seed(as.integer(map$county[i])*2L+as.integer(p=="D")+17L)
      ranks <- rank(z[[p]][match(years,z$year)],ties.method="random")
      u <- unlist(lapply(ranks,function(r) ((r-1)*blocks+sample.int(blocks)-.5)/(length(years)*blocks)))
      if (isTRUE(attr(history,"independent_replay"))) u <- sample(u)
      scores[i,] <- u
    }
    scores
  }
  list(L=rule("L"),D=rule("D"))
}

#' Solve a single bank merger draw from the paper's indexed data
#'
#' @param data,panel Selected-year Stan data and matching bank-county panel.
#' @param params Named parameter vector including gamma_kappa.
#' @param pair Buyer and target integer bank IDs in the Stan data.
#' @param county Use county-specific pricing.
#' @param exposure,min_volume Rival footprint threshold and minimum dollar volume.
#' @param history Optional county participation innovations. Only years before
#'   the evaluation year are used.
#' @return The calibrated game, pre-merger and scenario solutions, annual dollar
#'   savings, combined assets and savings in basis points of combined assets.
#' @export
bank_merger_draw <- function(data,panel,params,pair,county=FALSE,exposure=.5,min_volume=1e9,history=NULL) {
  if (!is.null(history)) {
    year <- unique(panel$year)
    if(length(year)!=1L || !is.finite(year)) stop("Historical shocks require a single evaluation year.")
    history <- history[history$year<year,,drop=FALSE]
  }
  solve_bank_merger(prepare_merger_game(data,panel,params,pair,county,exposure,min_volume,history),pair)
}
