test_that("county and footprint derivatives follow total owner profit in both regimes", {
  d <- .make_bank_test_data()
  for(county in c(FALSE,TRUE)) {
    sol <- simulate(bank_fit(.make_bank_test_params(),d),pair=c("A","B"),
                    county=county,min_volume=0)@model@result
    g <- sol$game
    owners <- c(1L,1L,3L)
    for(treasury in list(1:3,owners)) {
      x <- g$base_rates + .001*seq_along(g$base_rates)
      actual <- evaluate_rates(g,x,owners,treasury)
      for(i in seq_along(x)) {
        owner <- as.character(rep(owners[g$instrument_bank],2)[i])
        hi <- lo <- x; hi[i] <- hi[i]+1e-6;lo[i] <- lo[i]-1e-6
        deriv <- (evaluate_rates(g,hi,owners,treasury)$profit[owner]-
                  evaluate_rates(g,lo,owners,treasury)$profit[owner])/2e-6
        expect_equal(unname(deriv),actual$gradient[i],tolerance=1e-6)
      }
    }
  }
})
