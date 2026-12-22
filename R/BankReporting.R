# Convert solved bank scenarios to rate, incidence and liquidity tables.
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
    instrument <- if (p == "L") "Loans" else "Deposits"
    data.frame(Product=paste("Bank",LETTERS[j],instrument),
      Pre_Rate=rate(result$pre,p,bank),Comp_Rate=rate(result$comp,p,bank),
      Full_Rate=rate(result$full,p,bank),Pre_Volume_B=q(result$pre),Full_Volume_B=q(result$full),
      Instrument=instrument)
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
