#' Annual treasury shortfall cost at observed rates
#'
#' The cost in model units is kappa times the expected squared positive funding
#' gap divided by twice total assets. Model units are annual dollars when rates
#' are decimals and balances are dollars. The independent-shock specification
#' uses product Beta quadrature for one county and a Normal approximation for
#' multi-county portfolios. Repeated exposures in a county share its shocks.
#' @param market_size_L,market_size_D Potential market volumes.
#' @param s_cond_L,s_cond_D Conditional inside shares for the treasury.
#' @param outside_mu_L,outside_mu_D Baseline mean outside shares.
#' @param phi_out_L,phi_out_D Baseline outside precisions.
#' @param liquid_assets,liquidity_pressure Measured liquid buffer and mean pressure.
#' @param assets,kappa Total treasury assets and shortfall curvature in rate units.
#' @param market_id County IDs for exposure rows.
#' @param K Number of single-market quadrature nodes per product.
#' @return Mean pressure, stress SD, shortfall probability and expected annual penalty.
#' @export
calc_portfolio_liquidity <- function(market_size_L,market_size_D,s_cond_L,s_cond_D,
  outside_mu_L,outside_mu_D,phi_out_L,phi_out_D,liquid_assets,liquidity_pressure,
  assets,kappa,market_id=seq_along(s_cond_L),K=20L) {
  .bank_portfolio(market_size_L,market_size_D,s_cond_L,s_cond_D,outside_mu_L,outside_mu_D,
    phi_out_L,phi_out_D,liquid_assets,liquidity_pressure,assets,kappa,market_id,K,NULL)
}

#' Monte Carlo comparison for the annual treasury shortfall cost
#'
#' Draws independent Beta participation by market and product and evaluates the
#' positive funding gap in each realization.
#' @inheritParams calc_portfolio_liquidity
#' @param draws Number of simulated states.
#' @param seed Optional random seed.
#' @return The same risk statistics as calc_portfolio_liquidity().
#' @export
simulate_beta_portfolio_liquidity <- function(market_size_L,market_size_D,s_cond_L,s_cond_D,
  outside_mu_L,outside_mu_D,phi_out_L,phi_out_D,liquid_assets,liquidity_pressure,
  assets,kappa,market_id=seq_along(s_cond_L),draws=50000L,seed=NULL) {
  if(!is.null(seed)) set.seed(seed)
  .bank_portfolio(market_size_L,market_size_D,s_cond_L,s_cond_D,outside_mu_L,outside_mu_D,
    phi_out_L,phi_out_D,liquid_assets,liquidity_pressure,assets,kappa,market_id,NULL,draws)
}

.bank_portfolio <- function(NL,ND,aL,aD,muL,muD,phiL,phiD,buffer,pressure,assets,kappa,market,K,draws) {
  m <- match(market,unique(market))
  first <- match(seq_len(max(m)),m)
  stopifnot(is.finite(assets), assets>0, is.finite(kappa), kappa>=0,
            is.finite(pressure), is.finite(buffer),length(NL)==length(m),length(ND)==length(m),
            length(aL)==length(m),length(aD)==length(m))
  cL <- group_sum(NL*aL,m,length(first)); cD <- group_sum(ND*aD,m,length(first))
  law <- function(mu,phi) {
    mu <- rep_len(mu,length(m)); phi <- rep_len(phi,length(m))
    stopifnot(all(mu==mu[first][m]),all(phi==phi[first][m]),all(mu>0 & mu<1),all(phi>0))
    if(is.null(draws)) {
      q <- participation_law(mu[first],phi[first],K)
      I <- plogis(q$log_odds); w <- q$weight
    } else {
      stopifnot(draws>=2)
      I <- matrix(stats::rbeta(draws*length(first),(1-mu[first])*phi[first],mu[first]*phi[first]),nrow=length(first))
      w <- matrix(1/draws,nrow(I),ncol(I))
    }
    mean <- 1-mu[first]
    list(I=I,weight=w,m1=mean,var=mean*(1-mean)/(1+phi[first]),cov12=rowSums(w*(I-mean)*I^2))
  }
  L <- law(muL,phiL); D <- law(muD,phiD)
  bank <- data.frame(pressure=pressure,buffer=buffer,assets=assets,kappa=kappa,
                     QL=sum(cL*L$m1),QD=sum(cD*D$m1))
  x <- treasury_scores(cL,cD,L,D,seq_along(first),bank,TRUE,!is.null(draws))
  list(mu_W=pressure,sigma_W=x$sd,tail_probability=x$tail,expected_liq_penalty=x$cost)
}
